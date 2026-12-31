//! Structural LIR tests for post-check wrapper inlining.

const std = @import("std");
const collections = @import("collections");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const eval = @import("eval");
const lir = @import("lir");
const postcheck = @import("postcheck");
const helpers = eval.test_helpers;

const Allocator = std.mem.Allocator;
const LIR = lir.LIR;
const GuardedList = lir.LirStore.GuardedList;
const layout_mod = @import("layout");
const LayoutIdx = layout_mod.Idx;
const MonoAst = postcheck.Monotype.Ast;
const MonoLower = postcheck.Monotype.Lower;

const TestError = helpers.TestHelperError || eval.BuiltinModules.InitError || lir.CheckedPipeline.LowerResourceError || @import("static_data").MaterializationError || error{
    TestExpectedEqual,
    TestUnexpectedResult,
    MissingRootProcedure,
    MissingProcSpec,
    MissingCallable,
    MissingDbgRoot,
    MissingIterCollectWorker,
    MissingSpecializedWorker,
};

const PeakAllocator = struct {
    child: Allocator,
    mutex: std.atomic.Mutex = .unlocked,
    current_bytes: usize = 0,
    peak_bytes: usize = 0,

    fn allocator(self: *PeakAllocator) Allocator {
        return .{
            .ptr = self,
            .vtable = &.{
                .alloc = alloc,
                .resize = resize,
                .remap = remap,
                .free = free,
            },
        };
    }

    fn lock(self: *PeakAllocator) void {
        while (!self.mutex.tryLock()) std.atomic.spinLoopHint();
    }

    fn noteResize(self: *PeakAllocator, old_len: usize, new_len: usize) void {
        self.current_bytes -= old_len;
        self.current_bytes += new_len;
        self.peak_bytes = @max(self.peak_bytes, self.current_bytes);
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        self.lock();
        defer self.mutex.unlock();
        const result = self.child.rawAlloc(len, alignment, ret_addr);
        if (result != null) self.noteResize(0, len);
        return result;
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        self.lock();
        defer self.mutex.unlock();
        if (!self.child.rawResize(memory, alignment, new_len, ret_addr)) return false;
        self.noteResize(memory.len, new_len);
        return true;
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        self.lock();
        defer self.mutex.unlock();
        const result = self.child.rawRemap(memory, alignment, new_len, ret_addr);
        if (result != null) self.noteResize(memory.len, new_len);
        return result;
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        self.lock();
        defer self.mutex.unlock();
        self.child.rawFree(memory, alignment, ret_addr);
        self.noteResize(memory.len, 0);
    }
};

var shared_test_builtins: ?eval.BuiltinModules = null;
var shared_test_builtins_mutex: std.Io.Mutex = .init;

const LoweredSource = struct {
    resources: helpers.ParsedResources,
    lowered: lir.CheckedPipeline.LoweredProgram,

    fn deinit(self: *LoweredSource, allocator: Allocator) void {
        self.lowered.deinit();
        helpers.cleanupParseAndCanonical(allocator, self.resources);
    }
};

const LiftedSource = struct {
    resources: helpers.ParsedResources,
    lifted: postcheck.MonotypeLifted.Ast.Program,

    fn deinit(self: *LiftedSource, allocator: Allocator) void {
        self.lifted.deinit();
        helpers.cleanupParseAndCanonical(allocator, self.resources);
    }
};

const MonotypeSource = struct {
    resources: helpers.ParsedResources,
    mono: postcheck.Monotype.Ast.Program,

    fn deinit(self: *MonotypeSource, allocator: Allocator) void {
        self.mono.deinit();
        helpers.cleanupParseAndCanonical(allocator, self.resources);
    }
};

fn sharedPrePublishedBuiltin() TestError!helpers.PrePublishedBuiltin {
    shared_test_builtins_mutex.lockUncancelable(std.testing.io);
    defer shared_test_builtins_mutex.unlock(std.testing.io);

    if (shared_test_builtins == null) {
        shared_test_builtins = try eval.BuiltinModules.init(std.heap.page_allocator, std.testing.io);
    }

    return .{
        .env = shared_test_builtins.?.builtin_module.env,
        .indices = shared_test_builtins.?.builtin_indices,
        .artifact = &shared_test_builtins.?.checked_artifact,
    };
}

fn lowerModule(
    allocator: Allocator,
    source: []const u8,
    inline_mode: lir.CheckedPipeline.InlineMode,
) TestError!LoweredSource {
    return lowerModuleWithOptions(allocator, source, inline_mode, .{});
}

const LowerModuleOptions = struct {
    specialization_strategy: base.SpecializationStrategy = .lss,
    checked_module_state: lir.CheckedPipeline.CheckedModuleState = .complete,
    inline_expects: lir.CheckedPipeline.InlineExpectMode = .run,
    tag_reachability: bool = false,
    promote_loop_appends: bool = true,
    prove_ranges: bool = false,
    list_in_place_map: bool = false,
    scoped_gvn: bool = false,
    spec_constr_clone_inlining: lir.CheckedPipeline.SpecConstrCloneInlining = .all_calls,
    imports: []const helpers.ModuleSource = &.{},
};

/// An inline mode with the SpecConstr clone-inlining scope it is lowered
/// under. `.wrappers_and_source_single_use` requires `.no_calls`.
const InlineSetting = struct {
    mode: lir.CheckedPipeline.InlineMode,
    clone_inlining: lir.CheckedPipeline.SpecConstrCloneInlining,
};

fn lowerModuleWithOptions(
    allocator: Allocator,
    source: []const u8,
    inline_mode: lir.CheckedPipeline.InlineMode,
    options: LowerModuleOptions,
) TestError!LoweredSource {
    // Published under the strategy the program is lowered under.
    const resources = try helpers.parseProgram(allocator, .module, source, options.imports, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin(), .strategy = options.specialization_strategy });
    errdefer helpers.cleanupParseAndCanonical(allocator, resources);

    const import_count = resources.import_artifacts.len + if (resources.borrowed_builtin_artifact == null) @as(usize, 0) else 1;
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, import_count);
    defer allocator.free(import_views);

    var view_index: usize = 0;
    if (resources.borrowed_builtin_artifact) |builtin_artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(builtin_artifact);
        view_index += 1;
    }
    for (resources.import_artifacts) |*artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(artifact);
        view_index += 1;
    }

    const main_def = resources.can.explicitRootDefByName("main") orelse return error.MissingRootProcedure;
    const main_request = for (resources.checked_artifact.root_requests.requests.items()) |request| {
        switch (request.source) {
            .def => |def| if (def == main_def) break request,
            .expr, .statement, .required_binding, .hoisted, .literal, .literal_argument => {},
        }
    } else return error.MissingRootProcedure;
    const published_roots = [_]check.CheckedArtifact.RootRequest{main_request};

    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
        allocator,
        .{
            .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
            .imports = import_views,
        },
        .{ .requests = &published_roots },
        .{
            .target_usize = base.target.TargetUsize.native,
            .prove_uniqueness = true,
            .consume_dead_boxes = false,
            .specialization_strategy = options.specialization_strategy,
            // The harness evaluates the root it lowers, so a `.boxy`
            // lowering of a compile-time root is the evaluator's.
            .boxy_compile_time = options.specialization_strategy == .boxy and main_request.abi == .compile_time,
            .checked_module_state = options.checked_module_state,
            .inline_mode = inline_mode,
            .inline_expects = options.inline_expects,
            .promote_loop_appends = .{ .value = options.promote_loop_appends },
            .prove_ranges = options.prove_ranges,
            .list_in_place_map = options.list_in_place_map,
            .scoped_gvn = options.scoped_gvn,
            .tag_reachability = options.tag_reachability,
            .spec_constr_clone_inlining = options.spec_constr_clone_inlining,
        },
    );
    errdefer lowered.deinit();

    // These fixtures execute the lowered program. Freeze its closed static
    // initializers as well as any data produced during compile-time evaluation.
    const exports = try eval.buildStaticDataForWidth(
        allocator,
        .{ .root = check.CheckedArtifact.loweringView(&resources.checked_artifact), .imports = import_views },
        &lowered,
        lowered.target_usize,
        .{},
    );
    if (lowered.frozen_static_data) |*frozen| frozen.deinit();
    lowered.frozen_static_data = .{ .allocator = allocator, .exports = exports };

    return .{
        .resources = resources,
        .lowered = lowered,
    };
}

fn monotypeCountersForModule(
    allocator: Allocator,
    source: []const u8,
) TestError!postcheck.Monotype.Lower.SpecializationCounters {
    return monotypeCountersForModuleWithImports(allocator, source, &.{});
}

fn lowerMonotypeModule(
    allocator: Allocator,
    source: []const u8,
) TestError!MonotypeSource {
    return lowerMonotypeModuleWithOptions(allocator, source, .{});
}

const LowerMonotypeOptions = struct {
    specialization_counters: ?*MonoLower.SpecializationCounters = null,
    diagnostics: ?*MonoLower.Diagnostics = null,
    post_check_executor: ?base.post_check_task_executor.Executor = null,
    root_selection: enum { all, test_expects } = .all,
};

fn lowerMonotypeModuleWithOptions(
    allocator: Allocator,
    source: []const u8,
    options: LowerMonotypeOptions,
) TestError!MonotypeSource {
    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    errdefer helpers.cleanupParseAndCanonical(allocator, resources);

    const import_count = resources.import_artifacts.len + if (resources.borrowed_builtin_artifact == null) @as(usize, 0) else 1;
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, import_count);
    defer allocator.free(import_views);

    var view_index: usize = 0;
    if (resources.borrowed_builtin_artifact) |builtin_artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(builtin_artifact);
        view_index += 1;
    }
    for (resources.import_artifacts) |*artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(artifact);
        view_index += 1;
    }

    var selected_test_roots = std.ArrayList(check.CheckedArtifact.RootRequest).empty;
    defer selected_test_roots.deinit(allocator);
    const root_requests = switch (options.root_selection) {
        .all => resources.checked_artifact.root_requests.requests.items(),
        .test_expects => blk: {
            for (resources.checked_artifact.root_requests.requests.items()) |request| {
                if (request.kind == .test_expect) try selected_test_roots.append(allocator, request);
            }
            break :blk selected_test_roots.items;
        },
    };

    const modules: postcheck.Common.CheckedModules = .{
        .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
        .imports = import_views,
    };
    try modules.demandBodyIndexes();
    var mono = try postcheck.Monotype.Lower.run(
        allocator,
        modules,
        .{
            .requests = root_requests,
        },
        .{
            .specialization_counters = options.specialization_counters,
            .diagnostics = options.diagnostics,
            .post_check_executor = options.post_check_executor,
        },
    );
    errdefer mono.deinit();

    return .{
        .resources = resources,
        .mono = mono,
    };
}

fn monotypeCountersForModuleWithImports(
    allocator: Allocator,
    source: []const u8,
    imports: []const helpers.ModuleSource,
) TestError!postcheck.Monotype.Lower.SpecializationCounters {
    var resources = try helpers.parseProgram(allocator, .module, source, imports, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const import_count = resources.import_artifacts.len + if (resources.borrowed_builtin_artifact == null) @as(usize, 0) else 1;
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, import_count);
    defer allocator.free(import_views);

    var view_index: usize = 0;
    if (resources.borrowed_builtin_artifact) |builtin_artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(builtin_artifact);
        view_index += 1;
    }
    for (resources.import_artifacts) |*artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(artifact);
        view_index += 1;
    }

    var counters: postcheck.Monotype.Lower.SpecializationCounters = .{};
    const modules: postcheck.Common.CheckedModules = .{
        .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
        .imports = import_views,
    };
    try modules.demandBodyIndexes();
    var mono = try postcheck.Monotype.Lower.run(
        allocator,
        modules,
        .{ .requests = resources.checked_artifact.root_requests.requests.items() },
        .{ .specialization_counters = &counters },
    );
    defer mono.deinit();

    return counters;
}

const ExpectedMonotypeSpecializationCounters = struct {
    template_requests: u64,
    template_hits: u64,
    template_misses: u64,
    nested_requests: u64,
    nested_hits: u64,
    nested_misses: u64,
    template_lookup_candidates: u64 = 0,
    nested_lookup_candidates: u64 = 0,
    specialization_type_digest_requests: u64,
    max_specialization_type_digest_cache_hits: u64,
    max_specialization_type_digest_cache_misses: u64,
    max_specialization_type_digest_nodes_visited: u64,
    exact_type_checks: u64 = 0,
    nominal_backing_reuses: u64,
    nominal_backing_instantiations: u64,
    evidence_missing: u64 = 0,
};

fn expectMonotypeSpecializationCountersWithin(
    counters: MonoLower.SpecializationCounters,
    expected: ExpectedMonotypeSpecializationCounters,
) TestError!void {
    try std.testing.expectEqual(expected.template_requests, counters.template_requests);
    try std.testing.expectEqual(expected.template_hits, counters.template_hits);
    try std.testing.expectEqual(expected.template_misses, counters.template_misses);
    try std.testing.expectEqual(expected.nested_requests, counters.nested_requests);
    try std.testing.expectEqual(expected.nested_hits, counters.nested_hits);
    try std.testing.expectEqual(expected.nested_misses, counters.nested_misses);
    try std.testing.expectEqual(expected.template_lookup_candidates, counters.template_lookup_candidates);
    try std.testing.expectEqual(expected.nested_lookup_candidates, counters.nested_lookup_candidates);
    try std.testing.expectEqual(expected.specialization_type_digest_requests, counters.specialization_type_digest_requests);
    try std.testing.expect(counters.specialization_type_digest_cache_hits <= expected.max_specialization_type_digest_cache_hits);
    try std.testing.expect(counters.specialization_type_digest_cache_misses <= expected.max_specialization_type_digest_cache_misses);
    try std.testing.expect(counters.specialization_type_digest_nodes_visited <= expected.max_specialization_type_digest_nodes_visited);
    try std.testing.expectEqual(expected.exact_type_checks, counters.exact_type_checks);
    try std.testing.expectEqual(expected.nominal_backing_reuses, counters.nominal_backing_reuses);
    try std.testing.expectEqual(expected.nominal_backing_instantiations, counters.nominal_backing_instantiations);
    try std.testing.expectEqual(expected.evidence_missing, counters.evidence_missing);
}

const StructuralJsonMonotypeStats = struct {
    functions: usize,
    definitions: usize,
    expressions: usize,
    static_candidates: usize,
    locals: usize,
    template_misses: u64,
    nested_misses: u64,
};

const StructuralJsonOperation = enum { parse, encode };

fn structuralJsonSource(
    allocator: Allocator,
    field_count: usize,
    field_ty: []const u8,
    operation: StructuralJsonOperation,
) Allocator.Error![]u8 {
    var source = std.ArrayList(u8).empty;
    errdefer source.deinit(allocator);

    try source.appendSlice(allocator,
        \\Shape : {
        \\
    );
    for (0..field_count) |field_index| {
        const field = try std.fmt.allocPrint(
            allocator,
            "    f{d} : {s},\n",
            .{ field_index, field_ty },
        );
        defer allocator.free(field);
        try source.appendSlice(allocator, field);
    }
    try source.appendSlice(allocator, "}\n\n");
    switch (operation) {
        .parse => try source.appendSlice(allocator,
            \\main : Str -> Try(Shape, [InvalidJson(Str)])
            \\main = |json| Json.parse(json)
            \\
        ),
        .encode => try source.appendSlice(allocator,
            \\main : Shape -> Str
            \\main = |value| Json.to_str(value)
            \\
        ),
    }

    return try source.toOwnedSlice(allocator);
}

fn nestedOptionalStructuralJsonParserSource(
    allocator: Allocator,
    field_count: usize,
) Allocator.Error![]u8 {
    var source = std.ArrayList(u8).empty;
    errdefer source.deinit(allocator);

    try source.appendSlice(allocator,
        \\Fields : {
        \\
    );
    for (0..field_count) |field_index| {
        const field = try std.fmt.allocPrint(
            allocator,
            "    f{d} : Try(Str, [Missing]),\n",
            .{field_index},
        );
        defer allocator.free(field);
        try source.appendSlice(allocator, field);
    }
    try source.appendSlice(allocator,
        \\}
        \\
        \\Shape : { outer : Try({ mid : Try({ inner : Try(Fields, [Missing]) }, [Missing]) }, [Missing]) }
        \\
        \\main : Str -> Try(Shape, [InvalidJson(Str)])
        \\main = |json| Json.parse(json)
        \\
    );

    return try source.toOwnedSlice(allocator);
}

fn structuralJsonMonotypeStatsForSource(
    allocator: Allocator,
    source: []const u8,
) TestError!StructuralJsonMonotypeStats {
    var counters: MonoLower.SpecializationCounters = .{};
    var lowered = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .specialization_counters = &counters,
    });
    defer lowered.deinit(allocator);

    var static_candidates: usize = 0;
    for (lowered.mono.view().exprs) |expr| {
        if (expr.data == .static_data_candidate) static_candidates += 1;
    }

    return .{
        .functions = lowered.mono.view().fns.len,
        .definitions = lowered.mono.view().defs.len,
        .expressions = lowered.mono.view().exprs.len,
        .static_candidates = static_candidates,
        .locals = lowered.mono.view().locals.len,
        .template_misses = counters.template_misses,
        .nested_misses = counters.nested_misses,
    };
}

fn structuralJsonMonotypeStats(
    allocator: Allocator,
    field_count: usize,
    field_ty: []const u8,
    operation: StructuralJsonOperation,
) TestError!StructuralJsonMonotypeStats {
    const source = try structuralJsonSource(allocator, field_count, field_ty, operation);
    defer allocator.free(source);

    return structuralJsonMonotypeStatsForSource(allocator, source);
}

const StructuralJsonLirStats = struct {
    procedures: usize,
    statements: usize,
    locals: usize,
    reference_counting: usize,
    decrefs: usize,
    conditional_decrefs: usize,
};

fn structuralJsonLirStats(
    allocator: Allocator,
    field_count: usize,
    field_ty: []const u8,
    operation: StructuralJsonOperation,
) TestError!StructuralJsonLirStats {
    const source = try structuralJsonSource(allocator, field_count, field_ty, operation);
    defer allocator.free(source);

    var lowered = try lowerModule(allocator, source, .wrappers);
    defer lowered.deinit(allocator);
    const store = &lowered.lowered.lir_result.store;
    var reference_counting: usize = 0;
    var decrefs: usize = 0;
    var conditional_decrefs: usize = 0;
    for (store.getCFStmts()) |stmt| {
        if (stmt == .decref) {
            reference_counting += 1;
            decrefs += 1;
        } else if (stmt == .decref_if_initialized) {
            reference_counting += 1;
            conditional_decrefs += 1;
        }
    }
    return .{
        .procedures = store.getProcSpecs().len,
        .statements = store.getCFStmts().len,
        .locals = store.getLocals().len,
        .reference_counting = reference_counting,
        .decrefs = decrefs,
        .conditional_decrefs = conditional_decrefs,
    };
}

const BoxyJsonParserCounts = struct {
    calls: usize = 0,
    releases: usize = 0,
};

/// Calls and inserted releases in the whole Boxy-lowered program for a `Shape`
/// of `field_count` string fields that `parse_sites` separate functions each
/// parse with `Json.parse`.
fn boxyStructuralJsonParserCounts(allocator: Allocator, field_count: usize, parse_sites: usize) TestError!BoxyJsonParserCounts {
    var source_buf = std.ArrayList(u8).empty;
    defer source_buf.deinit(allocator);
    try source_buf.appendSlice(allocator, "Shape : {\n");
    for (0..field_count) |field_index| {
        const field = try std.fmt.allocPrint(allocator, "    f{d} : Str,\n", .{field_index});
        defer allocator.free(field);
        try source_buf.appendSlice(allocator, field);
    }
    try source_buf.appendSlice(allocator, "}\n");
    for (0..parse_sites) |site| {
        const parse_fn = try std.fmt.allocPrint(
            allocator,
            "\nparse_shape{d} : Str -> Try(Shape, [InvalidJson(Str)])\nparse_shape{d} = |json| Json.parse(json)\n",
            .{ site, site },
        );
        defer allocator.free(parse_fn);
        try source_buf.appendSlice(allocator, parse_fn);
    }
    try source_buf.appendSlice(allocator, "\nmain : Str -> Bool\nmain = |json| ");
    for (0..parse_sites) |site| {
        const use = try std.fmt.allocPrint(allocator, "{s}parse_shape{d}(json).is_ok()", .{ if (site == 0) "" else " and ", site });
        defer allocator.free(use);
        try source_buf.appendSlice(allocator, use);
    }
    try source_buf.appendSlice(allocator, "\n");
    const source = source_buf.items;

    var compiled = try helpers.compileForTarget(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin(), .strategy = .boxy },
    );
    defer compiled.deinit(allocator);
    var counts = BoxyJsonParserCounts{};
    for (compiled.lowered.view.store.getCFStmts()) |stmt| {
        if (stmt == .assign_call or stmt == .assign_call_erased) counts.calls += 1;
        if (stmt == .decref or stmt == .decref_if_initialized) counts.releases += 1;
    }
    return counts;
}

/// Increfs in the whole Boxy-lowered program for a `Shape` of `field_count`
/// string fields that one function encodes with `Json.to_str`.
fn boxyStructuralJsonEncoderIncrefs(allocator: Allocator, field_count: usize) TestError!usize {
    var source_buf = std.ArrayList(u8).empty;
    defer source_buf.deinit(allocator);
    try source_buf.appendSlice(allocator, "Shape : {\n");
    for (0..field_count) |field_index| {
        const field = try std.fmt.allocPrint(allocator, "    f{d} : Str,\n", .{field_index});
        defer allocator.free(field);
        try source_buf.appendSlice(allocator, field);
    }
    try source_buf.appendSlice(allocator,
        \\}
        \\
        \\encode_shape : Shape -> Str
        \\encode_shape = |shape| Json.to_str(shape)
        \\
        \\main : Shape -> Bool
        \\main = |shape| encode_shape(shape).is_empty()
        \\
    );

    var compiled = try helpers.compileForTarget(
        allocator,
        std.testing.io,
        .module,
        source_buf.items,
        &.{},
        .native,
        .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin(), .strategy = .boxy },
    );
    defer compiled.deinit(allocator);
    var increfs: usize = 0;
    for (compiled.lowered.view.store.getCFStmts()) |stmt| {
        if (stmt == .incref) increfs += 1;
    }
    return increfs;
}

fn structuralJsonLirPeakBytes(field_count: usize) TestError!usize {
    const source = try structuralJsonSource(std.testing.allocator, field_count, "Str", .parse);
    defer std.testing.allocator.free(source);

    var peak_allocator = PeakAllocator{ .child = std.testing.allocator };
    const allocator = peak_allocator.allocator();
    var lowered = try lowerModule(allocator, source, .wrappers);
    lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), peak_allocator.current_bytes);
    return peak_allocator.peak_bytes;
}

fn lowerModuleWithInlineExpects(
    allocator: Allocator,
    source: []const u8,
    inline_mode: lir.CheckedPipeline.InlineMode,
    inline_expects: lir.CheckedPipeline.InlineExpectMode,
) TestError!LoweredSource {
    return lowerModuleWithOptions(allocator, source, inline_mode, .{ .inline_expects = inline_expects });
}

fn lowerModuleWithProcDebugNames(
    allocator: Allocator,
    source: []const u8,
    inline_mode: lir.CheckedPipeline.InlineMode,
) TestError!LoweredSource {
    return lowerModuleWithOptions(allocator, source, inline_mode, .{});
}

fn mainProcArgLayouts(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) TestError![]LayoutIdx {
    const proc = lowered.lir_result.store.getProcSpec(try rootProc(lowered));
    const arg_locals = lowered.lir_result.store.getLocalSpan(proc.args);
    const arg_layouts = try allocator.alloc(LayoutIdx, arg_locals.len);
    errdefer allocator.free(arg_layouts);

    for (0..arg_locals.len) |index| {
        const local_id = GuardedList.at(arg_locals, index);
        arg_layouts[index] = lowered.lir_result.store.getLocal(local_id).layout_idx;
    }

    return arg_layouts;
}

fn runLoweredWithHostEvents(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) TestError!eval.RuntimeHostEnv.RecordedRun {
    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();

    var static_data = try FrozenStaticData.init(allocator, lowered);
    defer static_data.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &lowered.lir_result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &lowered.lir_result.store,
        &lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();
    static_data.install(&interpreter);

    const arg_layouts = try mainProcArgLayouts(allocator, lowered);
    defer allocator.free(arg_layouts);

    const result = interpreter.eval(.{
        .proc_id = try rootProc(lowered),
        .arg_layouts = arg_layouts,
    }) catch |err| switch (err) {
        error.Crash => {
            runtime_env.noteCrash(interpreter.getCrashMessage());
            return runtime_env.snapshot(allocator);
        },
        error.DivisionByZero,
        error.ExpectErr,
        error.InvalidHostedFunctionSignature,
        error.OutOfMemory,
        error.RuntimeError,
        error.UnsupportedHostedFunction,
        => return err,
    };
    switch (result) {
        .value => {},
    }

    return runtime_env.snapshot(allocator);
}

fn expectOptimizedDbgEvents(source: []const u8, expected: []const []const u8) TestError!void {
    const allocator = std.testing.allocator;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var run = try runLoweredWithHostEvents(allocator, &optimized.lowered);
    defer run.deinit(allocator);

    try std.testing.expectEqual(eval.RuntimeHostEnv.Termination.returned, run.termination);
    try std.testing.expectEqual(expected.len, run.events.len);
    for (expected, run.events) |expected_event, actual_event| {
        switch (actual_event) {
            .dbg => |msg| try std.testing.expectEqualStrings(expected_event, msg),
            .expect_failed, .crashed, .effect => return error.TestUnexpectedResult,
        }
    }
}

const DebugEffectCounts = struct {
    debug: usize = 0,
    expect: usize = 0,
};

fn countDebugEffectStmts(lowered: *const lir.CheckedPipeline.LoweredProgram) DebugEffectCounts {
    var counts = DebugEffectCounts{};
    for (lowered.lir_result.store.getCFStmts()) |stmt| {
        switch (stmt) {
            .debug => counts.debug += 1,
            .expect => counts.expect += 1,
            .init_uninitialized,
            .assign_ref,
            .dyn,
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
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => {},
        }
    }
    return counts;
}

test "optimized inline expect lowering omits expects and keeps dbg" {
    const allocator = std.testing.allocator;
    const source =
        \\main : I64
        \\main = {
        \\    dbg 1
        \\    expect False
        \\    expect 1 == 1
        \\    2
        \\}
    ;

    var run_effects = try lowerModuleWithInlineExpects(allocator, source, .wrappers, .run);
    defer run_effects.deinit(allocator);

    const run_counts = countDebugEffectStmts(&run_effects.lowered);
    try std.testing.expect(run_counts.debug > 0);
    try std.testing.expect(run_counts.expect > 0);

    var omitted_effects = try lowerModuleWithInlineExpects(allocator, source, .wrappers, .omit);
    defer omitted_effects.deinit(allocator);

    const omitted_counts = countDebugEffectStmts(&omitted_effects.lowered);
    try std.testing.expect(omitted_counts.debug > 0);
    try std.testing.expectEqual(@as(usize, 0), omitted_counts.expect);
}

test "nominal record metadata carries only explicit layout order" {
    const allocator = std.testing.allocator;
    var lowered = try lowerMonotypeModuleWithOptions(allocator,
        \\Plain := { z : U8, a : U64 }
        \\Padded := { z : U8, _ : {}, a : U64 }
        \\
        \\main : Plain, Padded -> (Plain, Padded)
        \\main = |plain, padded| (plain, padded)
    , .{});
    defer lowered.deinit(allocator);

    var found_plain = false;
    var found_padded = false;
    for (0..lowered.mono.types.types.len()) |index| {
        const content = lowered.mono.types.get(@fromBackingInt(@intCast(index)));
        if (content != .named) continue;
        const named = content.named;
        const name = lowered.mono.names.typeNameText(named.def.type_name);
        if (std.mem.eql(u8, name, "Plain")) {
            found_plain = true;
            try std.testing.expectEqual(@as(u32, 0), named.declared_order.len);
        } else if (std.mem.eql(u8, name, "Padded")) {
            found_padded = true;
            try std.testing.expectEqual(@as(u32, 3), named.declared_order.len);
        }
    }
    try std.testing.expect(found_plain);
    try std.testing.expect(found_padded);
}

test "nominal record lays out fields in declared order" {
    const allocator = std.testing.allocator;
    // The unnamed `_ : {}` field opts this nominal record into declared-order
    // layout, so { z: U16, y: U16, x: U32 } is kept verbatim. Without the marker
    // it would sort structurally and hoist the U32 to offset 0.
    const source =
        \\Account := { z : U16, y : U16, x : U32, _ : {} }
        \\
        \\main : Account -> Account
        \\main = |account| account
    ;

    var lowered_source = try lowerModule(allocator, source, .wrappers);
    defer lowered_source.deinit(allocator);
    const lowered = &lowered_source.lowered;

    const proc = lowered.lir_result.store.getProcSpec(try rootProc(lowered));
    const layout_val = lowered.lir_result.layouts.getLayout(proc.ret_layout);
    try std.testing.expectEqual(layout_mod.LayoutTag.struct_, layout_val.tag);

    const struct_idx = layout_val.getStruct().idx;
    // Field at memory position 0 is the first declared field z (U16); an
    // alphabetical or alignment layout would put the U32 (x) there instead.
    try std.testing.expectEqual(LayoutIdx.u16, lowered.lir_result.layouts.getStructFieldLayout(struct_idx, 0));
    // z (original/lexicographic field index 2) at offset 0, x (index 0) at 4.
    try std.testing.expectEqual(@as(u32, 0), lowered.lir_result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 2));
    try std.testing.expectEqual(@as(u32, 4), lowered.lir_result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try std.testing.expectEqual(@as(u32, 8), lowered.lir_result.layouts.getStructSize(struct_idx));
}

test "imported nominal record lays out fields in declared order" {
    const allocator = std.testing.allocator;
    const acct_module =
        \\Account := { z : U16, y : U16, x : U32, _ : {} }
    ;
    // An imported nominal record must lay out identically to a local one, or
    // values would be read with the wrong offsets across module boundaries.
    const source =
        \\import Acct exposing [Account]
        \\
        \\main : Account -> Account
        \\main = |account| account
    ;

    var lowered_source = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .imports = &.{.{ .name = "Acct", .source = acct_module }},
    });
    defer lowered_source.deinit(allocator);
    const lowered = &lowered_source.lowered;

    const proc = lowered.lir_result.store.getProcSpec(try rootProc(lowered));
    const layout_val = lowered.lir_result.layouts.getLayout(proc.ret_layout);
    try std.testing.expectEqual(layout_mod.LayoutTag.struct_, layout_val.tag);

    const struct_idx = layout_val.getStruct().idx;
    try std.testing.expectEqual(LayoutIdx.u16, lowered.lir_result.layouts.getStructFieldLayout(struct_idx, 0));
    try std.testing.expectEqual(@as(u32, 8), lowered.lir_result.layouts.getStructSize(struct_idx));
}

test "nominal record reserves unnamed padding fields without inflating alignment" {
    const allocator = std.testing.allocator;
    // Mirrors a C `struct { uint8_t a; char pad[3]; uint32_t b; }`: the three
    // unnamed bytes hold the explicit padding so `b` lands at offset 4 without
    // the compiler inserting alignment padding of its own.
    const source =
        \\Padded := { a : U8, _ : U8, _ : U8, _ : U8, b : U32 }
        \\
        \\main : Padded -> Padded
        \\main = |padded| padded
    ;

    var lowered_source = try lowerModule(allocator, source, .wrappers);
    defer lowered_source.deinit(allocator);
    const lowered = &lowered_source.lowered;

    const proc = lowered.lir_result.store.getProcSpec(try rootProc(lowered));
    const layout_val = lowered.lir_result.layouts.getLayout(proc.ret_layout);
    try std.testing.expectEqual(layout_mod.LayoutTag.struct_, layout_val.tag);

    const struct_idx = layout_val.getStruct().idx;
    // The committed struct keeps the named fields plus three padding spacers.
    try std.testing.expectEqual(@as(u16, 5), lowered.lir_result.layouts.getStructData(struct_idx).fields.count);
    // Named field a (lexicographic index 0) at offset 0, b (index 1) at offset 4.
    try std.testing.expectEqual(@as(u32, 0), lowered.lir_result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try std.testing.expectEqual(@as(u32, 4), lowered.lir_result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
    // Total size 8 and alignment 4 (padding bytes are alignment 1, so they do
    // not raise the struct's alignment above the U32's).
    try std.testing.expectEqual(@as(u32, 8), lowered.lir_result.layouts.getStructSize(struct_idx));
    try std.testing.expectEqual(@as(u64, 4), layout_val.alignment(.u64).toByteUnits());
}

/// A module whose unannotated `big` chains `links` method calls, used by
/// `uses` expects, each lowered as its own root.
fn methodChainExpectCounters(links: usize, uses: usize) TestError!MonoLower.SpecializationCounters {
    const allocator = std.testing.allocator;
    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "big = |a| {\n    b0 = a\n");
    for (1..links + 1) |i| try source.print(allocator, "    b{d} = b{d}.map(|x| x + 1)\n", .{ i, i - 1 });
    try source.print(allocator, "    b{d}\n}}\n", .{links});
    for (0..uses) |i| try source.print(allocator, "expect big([{d}.I64]) == [{d}]\n", .{ i, i + links });
    try source.appendSlice(allocator, "main = 0\n");

    var counters: MonoLower.SpecializationCounters = .{};
    var lowered = try lowerMonotypeModuleWithOptions(allocator, source.items, .{
        .specialization_counters = &counters,
        .root_selection = .test_expects,
    });
    defer lowered.deinit(allocator);
    return counters;
}

test "a generic method chain's relations are expanded once however many roots use it" {
    // Every expect is its own root and requests `big` at the same type. Only
    // the first request expands `big`'s dispatch relations and relates its
    // evidence contracts; the rest replay that expansion's summary.
    const few = try methodChainExpectCounters(6, 2);
    const many = try methodChainExpectCounters(6, 5);
    try std.testing.expect(few.template_dispatch_relation_replays > 0);
    try std.testing.expectEqual(few.template_dispatch_relation_replays, many.template_dispatch_relation_replays);
    try std.testing.expect(few.evidence_contract_relations > 0);
    try std.testing.expectEqual(few.evidence_contract_relations, many.evidence_contract_relations);
}

test "generic nominal record instantiates unnamed padding to the argument's size" {
    const allocator = std.testing.allocator;
    // A type-parameterized unnamed field (`_ : a`) must reserve the *instantiated*
    // size, exactly like a named field of the same type: `Foo(U64)` is 16 bytes
    // (x:U64 @0 plus 8 bytes of padding), just as `{ x : a, y : a }(U64)` would be.
    const source =
        \\Foo(a) := { x : a, _ : a }
        \\
        \\main : Foo(U64) -> Foo(U64)
        \\main = |foo| foo
    ;

    var lowered_source = try lowerModule(allocator, source, .wrappers);
    defer lowered_source.deinit(allocator);
    const lowered = &lowered_source.lowered;

    const proc = lowered.lir_result.store.getProcSpec(try rootProc(lowered));
    const layout_val = lowered.lir_result.layouts.getLayout(proc.ret_layout);
    try std.testing.expectEqual(layout_mod.LayoutTag.struct_, layout_val.tag);

    const struct_idx = layout_val.getStruct().idx;
    // x (the only named field) at offset 0; padding reserves the instantiated
    // sizeof(U64) = 8 bytes, so the whole struct is 16 bytes (not 8).
    try std.testing.expectEqual(@as(u16, 2), lowered.lir_result.layouts.getStructData(struct_idx).fields.count);
    try std.testing.expectEqual(@as(u32, 0), lowered.lir_result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try std.testing.expectEqual(@as(u32, 16), lowered.lir_result.layouts.getStructSize(struct_idx));
}

test "imported generic nominal record instantiates unnamed padding to the argument's size" {
    const allocator = std.testing.allocator;
    const foo_module =
        \\Foo(a) := { x : a, _ : a }
    ;
    // The importing module has its own unrelated `a`: the padding field must
    // still take this instance's argument, not any other variable of the
    // same shape.
    const source =
        \\import Foos exposing [Foo]
        \\
        \\keep : a -> a
        \\keep = |value| value
        \\
        \\main : Foo(U64) -> Foo(U64)
        \\main = |foo| keep(foo)
    ;

    var lowered_source = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .imports = &.{.{ .name = "Foos", .source = foo_module }},
    });
    defer lowered_source.deinit(allocator);
    const lowered = &lowered_source.lowered;

    const proc = lowered.lir_result.store.getProcSpec(try rootProc(lowered));
    const layout_val = lowered.lir_result.layouts.getLayout(proc.ret_layout);
    try std.testing.expectEqual(layout_mod.LayoutTag.struct_, layout_val.tag);

    const struct_idx = layout_val.getStruct().idx;
    try std.testing.expectEqual(@as(u16, 2), lowered.lir_result.layouts.getStructData(struct_idx).fields.count);
    try std.testing.expectEqual(@as(u32, 0), lowered.lir_result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try std.testing.expectEqual(@as(u32, 16), lowered.lir_result.layouts.getStructSize(struct_idx));
}

test "nominal record with a parenthesized backing still honors declared order and padding" {
    const allocator = std.testing.allocator;
    // The backing record is wrapped in parentheses. Parens are transparent here:
    // the unnamed field must still be accepted and the layout must match the
    // unparenthesized form (a@0, b@4, size 8, with three padding spacers).
    const source =
        \\Padded := ({ a : U8, _ : U8, _ : U8, _ : U8, b : U32 })
        \\
        \\main : Padded -> Padded
        \\main = |padded| padded
    ;

    var lowered_source = try lowerModule(allocator, source, .wrappers);
    defer lowered_source.deinit(allocator);
    const lowered = &lowered_source.lowered;

    const proc = lowered.lir_result.store.getProcSpec(try rootProc(lowered));
    const layout_val = lowered.lir_result.layouts.getLayout(proc.ret_layout);
    try std.testing.expectEqual(layout_mod.LayoutTag.struct_, layout_val.tag);

    const struct_idx = layout_val.getStruct().idx;
    try std.testing.expectEqual(@as(u16, 5), lowered.lir_result.layouts.getStructData(struct_idx).fields.count);
    try std.testing.expectEqual(@as(u32, 0), lowered.lir_result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try std.testing.expectEqual(@as(u32, 4), lowered.lir_result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
    try std.testing.expectEqual(@as(u32, 8), lowered.lir_result.layouts.getStructSize(struct_idx));
}

fn liftModuleAfterSpecConstr(
    allocator: Allocator,
    source: []const u8,
) TestError!LiftedSource {
    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    errdefer helpers.cleanupParseAndCanonical(allocator, resources);

    const import_count = resources.import_artifacts.len + if (resources.borrowed_builtin_artifact == null) @as(usize, 0) else 1;
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, import_count);
    defer allocator.free(import_views);

    var view_index: usize = 0;
    if (resources.borrowed_builtin_artifact) |builtin_artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(builtin_artifact);
        view_index += 1;
    }
    for (resources.import_artifacts) |*artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(artifact);
        view_index += 1;
    }

    const modules: postcheck.Common.CheckedModules = .{
        .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
        .imports = import_views,
    };
    try modules.demandBodyIndexes();
    var mono = try postcheck.Monotype.Lower.run(
        allocator,
        modules,
        .{ .requests = resources.checked_artifact.root_requests.requests.items() },
        .{},
    );
    var mono_owned = true;
    errdefer if (mono_owned) mono.deinit();

    var lifted = try postcheck.MonotypeLifted.Lift.run(allocator, mono);
    mono_owned = false;
    mono = undefined;
    errdefer lifted.deinit();

    try postcheck.MonotypeLifted.SpecConstr.run(allocator, &lifted, .all_calls);

    return .{
        .resources = resources,
        .lifted = lifted,
    };
}

// Repro for https://github.com/roc-lang/roc/issues/10461: specializing a
// constructor argument must preserve the distinct back edges of nested loops.
test "issue 10461 SpecConstr preserves nested loop back-edge arities" {
    const allocator = std.testing.allocator;
    const source =
        \\run : { inner_limit : U64 }, U64 -> U64
        \\run = |config, outer_limit| {
        \\    var $outer = 0.U64
        \\    var $total = 0.U64
        \\    while $outer < outer_limit {
        \\        var $inner = 0.U64
        \\        var $discard_a = 0.U64
        \\        var $discard_b = 0.U64
        \\        while $inner < config.inner_limit {
        \\            $inner = $inner + 1
        \\            $discard_a = $discard_a + 1
        \\            $discard_b = $discard_b + 1
        \\        }
        \\        $outer = $outer + 1
        \\        $total = $total + $inner + $discard_a
        \\    }
        \\    $total
        \\}
        \\
        \\main : Bool -> U64
        \\main = |flag| {
        \\    outer_limit = match flag {
        \\        Bool.True => 2
        \\        Bool.False => 3
        \\    }
        \\    run({ inner_limit: 1 }, outer_limit)
        \\}
    ;

    var lifted = try liftModuleAfterSpecConstr(allocator, source);
    defer lifted.deinit(allocator);
}

test "issue 10153 nested loops do not multiply SpecConstr callable functions" {
    const allocator = std.testing.allocator;
    // Repro for https://github.com/roc-lang/roc/issues/10153. Adding one fixed
    // nested loop may add its own worker family, but must not duplicate the
    // already-specialized callable graph produced by the generic Json wrapper.
    const single_loop_source =
        \\outer : List(U8) -> List(U8)
        \\outer = |xs| {
        \\    var $out = []
        \\    for x in xs {
        \\        $out = List.concat($out, inner(x))
        \\    }
        \\    $out
        \\}
        \\
        \\inner : U8 -> List(U8)
        \\inner = |x| [x]
        \\
        \\parse_response = |body|
        \\    match Json.parse(body) {
        \\        Ok(v) => Ok(v)
        \\        Err(_) => Err(Bad)
        \\    }
        \\
        \\main : {}
        \\main = {
        \\    _xs = outer([1, 2])
        \\    decoded : Try({ id : I32 }, _)
        \\    decoded = parse_response("{\"id\": 1}")
        \\    match decoded {
        \\        Ok(_) => {}
        \\        Err(_) => {}
        \\    }
        \\}
    ;
    const nested_loop_source =
        \\outer : List(U8) -> List(U8)
        \\outer = |xs| {
        \\    var $out = []
        \\    for x in xs {
        \\        $out = List.concat($out, inner(x))
        \\    }
        \\    $out
        \\}
        \\
        \\inner : U8 -> List(U8)
        \\inner = |x| {
        \\    var $out = []
        \\    for _y in 0..<1 {
        \\        $out = List.append($out, x)
        \\    }
        \\    $out
        \\}
        \\
        \\parse_response = |body|
        \\    match Json.parse(body) {
        \\        Ok(v) => Ok(v)
        \\        Err(_) => Err(Bad)
        \\    }
        \\
        \\main : {}
        \\main = {
        \\    _xs = outer([1, 2])
        \\    decoded : Try({ id : I32 }, _)
        \\    decoded = parse_response("{\"id\": 1}")
        \\    match decoded {
        \\        Ok(_) => {}
        \\        Err(_) => {}
        \\    }
        \\}
    ;

    var single_loop = try liftModuleAfterSpecConstr(allocator, single_loop_source);
    defer single_loop.deinit(allocator);
    var nested_loop = try liftModuleAfterSpecConstr(allocator, nested_loop_source);
    defer nested_loop.deinit(allocator);

    try std.testing.expect(nested_loop.lifted.fnCount() <= single_loop.lifted.fnCount() * 2);
    try std.testing.expect(nested_loop.lifted.exprCount() <= single_loop.lifted.exprCount() * 2);
}

test "issue 10165 higher-order decoder widens propagated error row" {
    const allocator = std.testing.allocator;
    // Repro for https://github.com/roc-lang/roc/issues/10165. A decoder that
    // propagates a leaf error with `?` may add its own error tag, and the
    // resulting higher-order callable must lower with that wider error row.
    const source =
        \\Stmt : {}
        \\
        \\str_dec : Str -> (List(Str) -> (Stmt -> Try(Str, [NoSuchField(Str), ..])))
        \\str_dec = |_name| |_cols| |_stmt| Ok("todo")
        \\
        \\main : {} -> Try({}, _)
        \\main = |_args| {
        \\    dec = decode_row(["status"])
        \\    row = dec({})?
        \\    _ = row
        \\    Ok({})
        \\}
        \\
        \\decode_row = |cols|
        \\    |stmt| {
        \\        status_str = str_dec("status")(cols)(stmt)?
        \\        match status_str {
        \\            "todo" => Ok(Todo)
        \\            _ => Err(ParseError("unknown status"))
        \\        }
        \\    }
    ;

    var lowered = try lowerModule(allocator, source, .none);
    defer lowered.deinit(allocator);

    var run = try runLoweredWithHostEvents(allocator, &lowered.lowered);
    defer run.deinit(allocator);
    try std.testing.expectEqual(eval.RuntimeHostEnv.Termination.returned, run.termination);
}

fn expectInlinePlanDecision(
    source: []const u8,
    fn_name: []const u8,
    expected: bool,
) TestError!void {
    try std.testing.expectEqual(expected, try inlinePlanDecision(source, fn_name));
}

/// Whether the inline plan inlines the function named `fn_name`.
fn inlinePlanDecision(source: []const u8, fn_name: []const u8) TestError!bool {
    const allocator = std.testing.allocator;
    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const import_count = resources.import_artifacts.len + if (resources.borrowed_builtin_artifact == null) @as(usize, 0) else 1;
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, import_count);
    defer allocator.free(import_views);

    var view_index: usize = 0;
    if (resources.borrowed_builtin_artifact) |builtin_artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(builtin_artifact);
        view_index += 1;
    }
    for (resources.import_artifacts) |*artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(artifact);
        view_index += 1;
    }

    const modules: postcheck.Common.CheckedModules = .{
        .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
        .imports = import_views,
    };
    try modules.demandBodyIndexes();
    var mono = try postcheck.Monotype.Lower.run(
        allocator,
        modules,
        .{ .requests = resources.checked_artifact.root_requests.requests.items() },
        .{},
    );
    var mono_owned = true;
    errdefer if (mono_owned) mono.deinit();

    var lifted = try postcheck.MonotypeLifted.Lift.run(allocator, mono);
    mono_owned = false;
    mono = undefined;
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();

    var procedure_usage = try postcheck.MonotypeLifted.SpecConstr.runAndCollectProcedureUsage(allocator, &lifted, .all_calls);
    defer procedure_usage.deinit();

    var solved = try postcheck.LambdaSolved.Solve.run(allocator, lifted);
    lifted_owned = false;
    lifted = undefined;
    defer solved.deinit();
    const spec_usage = try postcheck.LambdaSolved.Instances.procedureUsage(allocator, &solved, procedure_usage.items);
    defer allocator.free(spec_usage);

    var inline_plan = try postcheck.SolvedInline.analyze(allocator, .wrappers, spec_usage, &solved);
    defer inline_plan.deinit();
    const plan = inline_plan.view();

    // Every instance of the function decides alike.
    var decision: ?bool = null;
    for (0..solved.instances.specFnCount()) |index| {
        const spec_fn: postcheck.LambdaSolved.Instances.SpecFnId = @fromBackingInt(@as(u32, @intCast(index)));
        const fn_ = solved.lifted.getFn(solved.instances.specFnSource(spec_fn));
        const name_id = solved.lifted.procDebugName(fn_.symbol) orelse continue;
        const actual_name = solved.lifted.names.exportNameText(name_id);
        if (!std.mem.eql(u8, actual_name, fn_name)) continue;

        const inlined = plan.bodyForFn(spec_fn) != null;
        if (decision) |earlier| try std.testing.expectEqual(earlier, inlined);
        decision = inlined;
    }

    return decision orelse error.TestUnexpectedResult;
}

/// Both strategies execute with the immutable values materialized for their
/// lowered program, including stored builtin values and Boxy metadata.
const FrozenStaticData = struct {
    data: ?eval.InterpreterStaticData,

    fn init(allocator: Allocator, lowered: *const lir.CheckedPipeline.LoweredProgram) Allocator.Error!FrozenStaticData {
        const frozen = lowered.frozen_static_data orelse return .{ .data = null };
        return .{ .data = try eval.InterpreterStaticData.init(allocator, frozen.exports, lowered.lir_result.static_data_values.items.len) };
    }

    fn install(self: *FrozenStaticData, interpreter: *eval.Interpreter) void {
        const data = &(self.data orelse return);
        data.install(interpreter);
        data.ownByInterpreter(interpreter);
    }

    fn deinit(self: *FrozenStaticData) void {
        if (self.data) |*data| data.deinit();
    }
};

fn rootProc(lowered: *const lir.CheckedPipeline.LoweredProgram) TestError!LIR.LirProcSpecId {
    return lowered.main_proc orelse error.MissingRootProcedure;
}

fn collectAssignCallProcs(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    proc_id: LIR.LirProcSpecId,
) TestError![]LIR.LirProcSpecId {
    const proc = lowered.lir_result.store.getProcSpec(proc_id);
    const body = proc.body.get() orelse return allocator.alloc(LIR.LirProcSpecId, 0);

    var calls = std.ArrayList(LIR.LirProcSpecId).empty;
    errdefer calls.deinit(allocator);

    var work = std.ArrayList(LIR.CFStmtId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, body);

    var visited = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer visited.deinit();

    while (work.pop()) |stmt_id| {
        const visited_entry = try visited.getOrPut(stmt_id);
        if (visited_entry.found_existing) continue;

        switch (lowered.lir_result.store.getCFStmtImmediate(stmt_id).*) {
            .assign_ref => |stmt| try work.append(allocator, stmt.next),
            .assign_literal => |stmt| try work.append(allocator, stmt.next),
            .init_uninitialized => |stmt| try work.append(allocator, stmt.next),
            .store_struct => |stmt| try work.append(allocator, stmt.next),
            .store_tag => |stmt| try work.append(allocator, stmt.next),
            .assign_call => |stmt| {
                try calls.append(allocator, stmt.proc);
                try work.append(allocator, stmt.next);
            },
            .assign_call_erased => |stmt| try work.append(allocator, stmt.next),
            .assign_packed_erased_fn => |stmt| try work.append(allocator, stmt.next),
            .dyn => |stmt| try work.append(allocator, stmt.next),
            .assign_low_level => |stmt| try work.append(allocator, stmt.next),
            .assign_list => |stmt| try work.append(allocator, stmt.next),
            .assign_struct => |stmt| try work.append(allocator, stmt.next),
            .assign_tag => |stmt| try work.append(allocator, stmt.next),
            .set_local => |stmt| try work.append(allocator, stmt.next),
            .debug => |stmt| try work.append(allocator, stmt.next),
            .expect => |stmt| try work.append(allocator, stmt.next),
            .incref => |stmt| try work.append(allocator, stmt.next),
            .decref => |stmt| try work.append(allocator, stmt.next),
            .decref_if_initialized => |stmt| try work.append(allocator, stmt.next),
            .free => |stmt| try work.append(allocator, stmt.next),
            .switch_stmt => |stmt| {
                if (stmt.continuation) |continuation| try work.append(allocator, continuation);
                try work.append(allocator, stmt.default_branch);
                const branches = lowered.lir_result.store.getCFSwitchBranches(stmt.branches);
                for (0..branches.len) |i| {
                    const branch = GuardedList.at(branches, i);
                    try work.append(allocator, branch.body);
                }
            },
            .switch_initialized_payload => |stmt| {
                try work.append(allocator, stmt.initialized_branch);
                try work.append(allocator, stmt.uninitialized_branch);
            },
            .str_match => |stmt| {
                try work.append(allocator, stmt.on_match);
                try work.append(allocator, stmt.on_miss);
            },
            .str_match_set => |stmt| {
                const arms = lowered.lir_result.store.getStrMatchArms(stmt.arms);
                for (0..arms.len) |i| {
                    const arm = GuardedList.at(arms, i);
                    try work.append(allocator, arm.on_match);
                }
                try work.append(allocator, stmt.on_miss);
            },
            .join => |stmt| {
                try work.append(allocator, stmt.body);
                try work.append(allocator, stmt.remainder);
            },
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .jump,
            .ret,
            .crash,
            .expect_err,
            => {},
        }
    }

    return try calls.toOwnedSlice(allocator);
}

const ProcShape = struct {
    arg_count: usize,
    direct_call_count: usize = 0,
    erased_call_count: usize = 0,
    packed_erased_fn_count: usize = 0,
    low_level_count: usize = 0,
    list_len_count: usize = 0,
    list_get_unsafe_count: usize = 0,
    list_with_capacity_count: usize = 0,
    list_append_unsafe_count: usize = 0,
    list_reserve_count: usize = 0,
    list_reserve_for_append_count: usize = 0,
    str_count_utf8_bytes_count: usize = 0,
    str_concat_count: usize = 0,
    str_append_count: usize = 0,
    str_reserve_count: usize = 0,
    box_box_count: usize = 0,
    box_unbox_count: usize = 0,
    box_prepare_update_count: usize = 0,
    ptr_cast_count: usize = 0,
    ptr_load_count: usize = 0,
    ptr_store_count: usize = 0,
    self_call_count: usize = 0,
    switch_count: usize = 0,
    str_match_set_count: usize = 0,
    join_count: usize = 0,
    max_join_param_count: usize = 0,
    jump_count: usize = 0,
    struct_assign_count: usize = 0,
    tag_assign_count: usize = 0,
    store_struct_count: usize = 0,
    store_tag_count: usize = 0,
    incref_count: usize = 0,
    decref_count: usize = 0,
    decref_if_initialized_count: usize = 0,
    free_count: usize = 0,
};

fn collectProcShape(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    proc_id: LIR.LirProcSpecId,
) TestError!ProcShape {
    return collectLirResultProcShape(allocator, &lowered.lir_result, proc_id);
}

const IterCollectShape = enum {
    specialized,
    generic,
};

fn procShapeMatchesIterCollect(shape: ProcShape, wanted: IterCollectShape) bool {
    // Fingerprints of the `Iter.collect` -> `List.from_iter` worker over a range
    // (ranges are built on `Iter.custom`, so the worker's iterator argument is a
    // custom-step record). `from_iter` branches on the iterator's length: an Ok
    // length reserves the whole allocation up front and writes each item with the
    // unchecked append, while an Err(Unknown) length grows with the reserving append.
    // That per-element branch (the inner `match length`) accounts for the
    // worker's switch/join/jump counts, which are identical in both builds. The
    // builds differ in call structure: the generic worker leaves the range
    // step's iterator-rebuild helpers as four outgoing direct calls, while spec
    // constr inlines the step closure for the concrete range state, leaving at
    // most two.
    return switch (wanted) {
        .specialized => shape.arg_count == 1 and
            shape.direct_call_count <= 2 and
            shape.switch_count == 8 and
            shape.join_count == 11 and
            shape.jump_count == 15 and
            shape.struct_assign_count >= 2,
        .generic => shape.arg_count == 1 and
            shape.direct_call_count == 4 and
            shape.switch_count == 8 and
            shape.join_count == 11 and
            shape.jump_count == 15 and
            shape.struct_assign_count >= 2,
    };
}

fn reachableIterCollectShape(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    wanted: IterCollectShape,
) TestError!bool {
    var work = std.ArrayList(LIR.LirProcSpecId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, try rootProc(lowered));

    var visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer visited.deinit();

    while (work.pop()) |proc_id| {
        const visited_entry = try visited.getOrPut(proc_id);
        if (visited_entry.found_existing) continue;

        const shape = try collectProcShape(allocator, lowered, proc_id);
        if (procShapeMatchesIterCollect(shape, wanted)) return true;

        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        for (calls) |call| try work.append(allocator, call);
    }
    return false;
}

fn reachableProcShapeCount(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    comptime matches: fn (ProcShape) bool,
) TestError!usize {
    var work = std.ArrayList(LIR.LirProcSpecId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, try rootProc(lowered));

    var visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer visited.deinit();

    var count: usize = 0;
    while (work.pop()) |proc_id| {
        const visited_entry = try visited.getOrPut(proc_id);
        if (visited_entry.found_existing) continue;

        const shape = try collectProcShape(allocator, lowered, proc_id);
        if (matches(shape)) count += 1;

        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        for (calls) |call| try work.append(allocator, call);
    }
    return count;
}

fn reachableProcShape(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    comptime matches: fn (ProcShape) bool,
) TestError!bool {
    return (try reachableProcShapeCount(allocator, lowered, matches)) > 0;
}

fn markReachableLiftedExpr(
    program: *const postcheck.MonotypeLifted.Ast.Program,
    expr_id: postcheck.MonotypeLifted.Ast.ExprId,
    reachable: []bool,
) void {
    const index = @backingInt(expr_id);
    if (reachable[index]) return;
    reachable[index] = true;

    switch (program.getExprAt(index).data) {
        .@"unreachable",
        .local,
        .unit,
        .int_lit,
        .frac_f32_lit,
        .frac_f64_lit,
        .dec_lit,
        .str_lit,
        .bytes_lit,
        .crash,
        .comptime_exhaustiveness_failed,
        .uninitialized,
        .uninitialized_payload,
        => {},
        .fn_ref => |fn_ref| {
            const operands = program.captureOperandSpan(fn_ref.captures);
            for (0..operands.len) |i| {
                const operand = GuardedList.at(operands, i);
                markReachableLiftedExpr(program, operand.value, reachable);
            }
        },
        .list,
        .tuple,
        => |items| {
            const children = program.exprSpan(items);
            for (0..children.len) |i| markReachableLiftedExpr(program, GuardedList.at(children, i), reachable);
        },
        .record => |fields| {
            const field_exprs = program.fieldExprSpan(fields);
            for (0..field_exprs.len) |i| {
                const field = GuardedList.at(field_exprs, i);
                markReachableLiftedExpr(program, field.value, reachable);
            }
        },
        .tag => |tag| {
            const payloads = program.exprSpan(tag.payloads);
            for (0..payloads.len) |i| markReachableLiftedExpr(program, GuardedList.at(payloads, i), reachable);
        },
        .nominal,
        .dbg,
        .expect,
        => |child| markReachableLiftedExpr(program, child, reachable),
        .return_ => |ret| markReachableLiftedExpr(program, ret.value, reachable),
        .expect_err => |expect_err| markReachableLiftedExpr(program, expect_err.msg, reachable),
        .if_initialized_payload => |switch_| {
            markReachableLiftedExpr(program, switch_.cond, reachable);
            markReachableLiftedExpr(program, switch_.initialized, reachable);
            markReachableLiftedExpr(program, switch_.uninitialized, reachable);
        },
        .try_sequence => |sequence| {
            markReachableLiftedExpr(program, sequence.try_expr, reachable);
            markReachableLiftedExpr(program, sequence.ok_body, reachable);
        },
        .try_record_sequence => |sequence| {
            markReachableLiftedExpr(program, sequence.try_expr, reachable);
            markReachableLiftedExpr(program, sequence.ok_body, reachable);
        },
        .let_ => |let_| {
            markReachableLiftedExpr(program, let_.value, reachable);
            markReachableLiftedExpr(program, let_.rest, reachable);
        },
        .lambda,
        .def_ref,
        .fn_def,
        => {},
        .call_value => |call| {
            markReachableLiftedExpr(program, call.callee, reachable);
            const args = program.exprSpan(call.args);
            for (0..args.len) |i| markReachableLiftedExpr(program, GuardedList.at(args, i), reachable);
        },
        .call_proc => |call| {
            const args = program.exprSpan(call.args);
            for (0..args.len) |i| markReachableLiftedExpr(program, GuardedList.at(args, i), reachable);
            const operands = program.captureOperandSpan(call.captures);
            for (0..operands.len) |i| {
                const operand = GuardedList.at(operands, i);
                markReachableLiftedExpr(program, operand.value, reachable);
            }
        },
        .low_level => |call| {
            const args = program.exprSpan(call.args);
            for (0..args.len) |i| markReachableLiftedExpr(program, GuardedList.at(args, i), reachable);
        },
        .field_access => |field| markReachableLiftedExpr(program, field.receiver, reachable),
        .tuple_access => |access| markReachableLiftedExpr(program, access.tuple, reachable),
        .structural_eq => |eq| {
            markReachableLiftedExpr(program, eq.lhs, reachable);
            markReachableLiftedExpr(program, eq.rhs, reachable);
        },
        .structural_hash => |h| {
            markReachableLiftedExpr(program, h.value, reachable);
            markReachableLiftedExpr(program, h.hasher, reachable);
        },
        .match_ => |match| {
            markReachableLiftedExpr(program, match.scrutinee, reachable);
            const branches = program.branchSpan(match.branches);
            for (0..branches.len) |i| {
                const branch = GuardedList.at(branches, i);
                const bindings = program.stmtSpan(branch.bindings);
                for (0..bindings.len) |binding_index| {
                    markReachableLiftedStmt(program, GuardedList.at(bindings, binding_index), reachable);
                }
                if (branch.guard) |guard| markReachableLiftedExpr(program, guard, reachable);
                markReachableLiftedExpr(program, branch.body, reachable);
            }
        },
        .if_ => |if_| {
            const branches = program.ifBranchSpan(if_.branches);
            for (0..branches.len) |i| {
                const branch = GuardedList.at(branches, i);
                markReachableLiftedExpr(program, branch.cond, reachable);
                markReachableLiftedExpr(program, branch.body, reachable);
            }
            markReachableLiftedExpr(program, if_.final_else, reachable);
        },
        .block => |block| {
            const statements = program.stmtSpan(block.statements);
            for (0..statements.len) |i| markReachableLiftedStmt(program, GuardedList.at(statements, i), reachable);
            markReachableLiftedExpr(program, block.final_expr, reachable);
        },
        .loop_ => |loop| {
            const initial_values = program.exprSpan(loop.initial_values);
            for (0..initial_values.len) |i| markReachableLiftedExpr(program, GuardedList.at(initial_values, i), reachable);
            markReachableLiftedExpr(program, loop.body, reachable);
        },
        .break_ => |maybe| if (maybe) |value| markReachableLiftedExpr(program, value, reachable),
        .continue_ => |continue_| {
            const values = program.exprSpan(continue_.values);
            for (0..values.len) |i| markReachableLiftedExpr(program, GuardedList.at(values, i), reachable);
        },
    }
}

fn markReachableLiftedStmt(
    program: *const postcheck.MonotypeLifted.Ast.Program,
    stmt_id: postcheck.MonotypeLifted.Ast.StmtId,
    reachable: []bool,
) void {
    switch (program.getStmt(stmt_id)) {
        .let_ => |let_| markReachableLiftedExpr(program, let_.value, reachable),
        .expr,
        .expect,
        .dbg,
        => |expr| markReachableLiftedExpr(program, expr, reachable),
        .return_ => |ret| markReachableLiftedExpr(program, ret.value, reachable),
        .crash => {},
        .uninitialized => {},
    }
}

/// A specialized loop over `leaves` state leaves: a worker taking the leaves
/// as its arguments, or that worker localized as a join in a caller that
/// takes no arguments, which happens when the caller is the worker's only
/// user.
fn loopCarriesLeaves(shape: ProcShape, leaves: usize) bool {
    return shape.self_call_count == 0 and
        shape.jump_count >= 1 and
        (shape.arg_count == leaves or (shape.arg_count == 0 and shape.max_join_param_count >= leaves));
}

fn loopCarriesTwoLeaves(shape: ProcShape) bool {
    return loopCarriesLeaves(shape, 2);
}

fn directRecordWorkerIsSpecialized(shape: ProcShape) bool {
    return loopCarriesTwoLeaves(shape) and shape.struct_assign_count == 0;
}

fn directRecordWorkerIsGeneric(shape: ProcShape) bool {
    return shape.arg_count == 1 and
        shape.self_call_count == 0 and
        shape.jump_count >= 1 and
        shape.struct_assign_count >= 1;
}

fn whileRecordStateWorkerIsSpecialized(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count == 2 and
        shape.jump_count >= 2 and
        shape.struct_assign_count == 0;
}

fn whileRecordStateWorkerIsGeneric(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count == 1 and
        shape.jump_count >= 2;
}

/// The shape aggregate loop state takes without call specialization: join
/// scalarization carries the fields as separate join parameters. Pruning then
/// deletes the initializer builds that only fed them, so the loop has the
/// specialized worker's shape.
fn whileRecordStateWorkerIsScalarizedUnspecialized(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count >= 2 and
        shape.jump_count >= 2;
}

/// Loop state of a counter and a zero-capture callable without call
/// specialization: the callable's field is a parameter nothing reads, so
/// pruning removes it, and the loop carries only the counter and builds no
/// struct.
fn whileRecordStateWithUnreadCallableIsScalarized(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count == 1 and
        shape.jump_count >= 2 and
        shape.struct_assign_count == 0;
}

fn directTupleWorkerIsSpecialized(shape: ProcShape) bool {
    return loopCarriesTwoLeaves(shape) and shape.struct_assign_count == 0;
}

fn directTupleWorkerIsGeneric(shape: ProcShape) bool {
    return shape.arg_count == 1 and
        shape.self_call_count == 0 and
        shape.jump_count >= 1 and
        shape.struct_assign_count >= 1;
}

/// The shape a tail-recursive aggregate-state worker takes without call
/// specialization: the proc still receives the aggregate, but join
/// scalarization has dissolved the loop-carried wrapper, so the loop rebuilds
/// no struct and carries the fields as separate join parameters.
fn unspecializedWorkerLoopIsScalarized(shape: ProcShape) bool {
    return shape.arg_count == 1 and
        shape.self_call_count == 0 and
        shape.jump_count >= 1 and
        shape.struct_assign_count == 0 and
        shape.max_join_param_count >= 2;
}

fn unusedStateWorkerIsSpecialized(shape: ProcShape) bool {
    return shape.arg_count == 2 and
        shape.self_call_count == 0 and
        shape.jump_count >= 1 and
        shape.struct_assign_count == 0;
}

fn unusedStateWorkerIsGeneric(shape: ProcShape) bool {
    return shape.arg_count == 2 and
        shape.self_call_count == 0 and
        shape.jump_count >= 1 and
        shape.struct_assign_count >= 1;
}

fn taggedStepWorkerIsSpecialized(shape: ProcShape) bool {
    return loopCarriesTwoLeaves(shape) and shape.tag_assign_count == 0;
}

fn taggedStepWorkerIsGeneric(shape: ProcShape) bool {
    return shape.arg_count == 2 and
        shape.self_call_count == 0 and
        shape.jump_count >= 1 and
        shape.tag_assign_count >= 1;
}

fn multiTupleWorkerIsFullySpecialized(shape: ProcShape) bool {
    return loopCarriesLeaves(shape, 5) and shape.struct_assign_count == 0;
}

fn multiTupleWorkerIsGeneric(shape: ProcShape) bool {
    return shape.arg_count == 3 and
        shape.self_call_count == 0 and
        shape.jump_count >= 1 and
        shape.struct_assign_count >= 2;
}

fn hasGroupedStrMatchSet(shape: ProcShape) bool {
    return shape.str_match_set_count == 1;
}

fn rootDirectCallTarget(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) TestError!LIR.LirProcSpecId {
    const root = try rootProc(lowered);
    const root_calls = try collectAssignCallProcs(allocator, lowered, root);
    defer allocator.free(root_calls);

    try std.testing.expectEqual(@as(usize, 1), root_calls.len);
    return root_calls[0];
}

fn expectRootDirectCallCount(
    source: []const u8,
    inline_mode: lir.CheckedPipeline.InlineMode,
    expected: usize,
) TestError!void {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator, source, inline_mode);
    defer lowered_source.deinit(allocator);

    const root_calls = try collectAssignCallProcs(allocator, &lowered_source.lowered, try rootProc(&lowered_source.lowered));
    defer allocator.free(root_calls);

    try std.testing.expectEqual(expected, root_calls.len);
}

fn expectRootTargetHasCalls(
    source: []const u8,
    inline_mode: lir.CheckedPipeline.InlineMode,
) TestError!void {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator, source, inline_mode);
    defer lowered_source.deinit(allocator);

    const target = try rootDirectCallTarget(allocator, &lowered_source.lowered);
    const target_calls = try collectAssignCallProcs(allocator, &lowered_source.lowered, target);
    defer allocator.free(target_calls);

    try std.testing.expect(target_calls.len > 0);
}

fn nestedSite(template: postcheck.Monotype.Ast.FnTemplate) ?postcheck.Monotype.Ast.NestedFn {
    return switch (template.fn_def) {
        .nested => |site| site,
        .local_template,
        .imported_template,
        .local_hosted,
        .imported_hosted,
        .checked_generated,
        .parser_runtime,
        .encoder_for_runtime,
        => null,
    };
}

fn sameNestedSourceSite(
    lhs: postcheck.Monotype.Ast.NestedFn,
    rhs: postcheck.Monotype.Ast.NestedFn,
) bool {
    return std.mem.eql(u8, lhs.owner.artifact.bytes[0..], rhs.owner.artifact.bytes[0..]) and
        lhs.owner.proc_base == rhs.owner.proc_base and
        lhs.owner.template == rhs.owner.template and
        lhs.site == rhs.site;
}

test "issue 13264 derived Try parser direct calls agree with their Monotype definitions" {
    // The nominal Try and its backing union share a layout, so evaluating the
    // round trip cannot detect a disagreement about the decoded value's type.
    const allocator = std.testing.allocator;
    var lowered = try lowerMonotypeModuleWithOptions(allocator,
        \\expect {
        \\    v : Try(U64, [C])
        \\    v = Ok(1.U64)
        \\    r : Try(Try(U64, [C]), [InvalidJson(Str)])
        \\    r = Json.parse(Json.to_str(v))
        \\    r == Ok(v)
        \\}
        \\
        \\main = 0
    , .{ .root_selection = .test_expects });
    defer lowered.deinit(allocator);

    const view = lowered.mono.view();
    try std.testing.expectEqual(@as(usize, 1), view.roots.len);
    var checked_calls: usize = 0;
    for (view.exprs, 0..) |expr, expr_index| {
        if (expr.data != .call_proc) continue;
        const call = expr.data.call_proc;
        // Demand-shaped calls deliberately keep the caller's types.
        if (call.demand_shaped) continue;
        for (view.defs, 0..) |def, def_index| {
            if (def.fn_id.get() != call.callee.func.local) continue;
            checked_calls += 1;
            if (!try lowered.mono.types.typeEql(view.names, expr.ty, def.ret)) {
                std.debug.print("call_proc expr {d} has type {d}, but callee def {d} returns type {d}\n", .{
                    expr_index, @backingInt(expr.ty), def_index, @backingInt(def.ret),
                });
                return error.TestExpectedEqual;
            }
            break;
        }
    }
    try std.testing.expect(checked_calls != 0);
}

test "issue 10121 optional JSON record encoder has linear Monotype function growth" {
    // Repro for https://github.com/roc-lang/roc/issues/10121: generated
    // functions should grow at most linearly with the encoded record shape.
    const allocator = std.testing.allocator;
    const four_fields = try structuralJsonMonotypeStats(allocator, 4, "Try(Str, [Missing])", .encode);
    const eight_fields = try structuralJsonMonotypeStats(allocator, 8, "Try(Str, [Missing])", .encode);

    const linear_bound = four_fields.functions * 2;
    if (eight_fields.functions > linear_bound) {
        std.debug.print(
            "optional JSON encoder generated {d} functions for 4 fields but {d} for 8 fields " ++
                "(template misses {d}->{d}, nested misses {d}->{d})\n",
            .{
                four_fields.functions,
                eight_fields.functions,
                four_fields.template_misses,
                eight_fields.template_misses,
                four_fields.nested_misses,
                eight_fields.nested_misses,
            },
        );
    }
    try std.testing.expect(eight_fields.functions <= linear_bound);
}

test "issue 10121 repeated nested JSON record fields share encoder helpers" {
    const allocator = std.testing.allocator;
    const four_fields = try structuralJsonMonotypeStats(allocator, 4, "{ bar : Str, count : U64 }", .encode);
    const eight_fields = try structuralJsonMonotypeStats(allocator, 8, "{ bar : Str, count : U64 }", .encode);

    if (eight_fields.functions > four_fields.functions + 4) {
        std.debug.print("nested JSON encoder functions 4={d} 8={d}\n", .{ four_fields.functions, eight_fields.functions });
    }
    try std.testing.expect(eight_fields.functions <= four_fields.functions + 4);
}

test "issue 10121 repeated nested JSON record fields share parser helpers" {
    const allocator = std.testing.allocator;
    const four_fields = try structuralJsonMonotypeStats(allocator, 4, "{ bar : Str, count : U64 }", .parse);
    const eight_fields = try structuralJsonMonotypeStats(allocator, 8, "{ bar : Str, count : U64 }", .parse);

    const linear_expression_bound = four_fields.expressions * 2;
    if (eight_fields.expressions > linear_expression_bound) {
        std.debug.print(
            "nested JSON parser Monotype size grew nonlinearly: " ++
                "defs {d}->{d}, exprs {d}->{d}, locals {d}->{d}\n",
            .{
                four_fields.definitions,
                eight_fields.definitions,
                four_fields.expressions,
                eight_fields.expressions,
                four_fields.locals,
                eight_fields.locals,
            },
        );
    }
    try std.testing.expect(eight_fields.expressions <= linear_expression_bound);
}

test "issue 10889 nested optional JSON parser specialization growth is bounded" {
    // Repro for https://github.com/roc-lang/roc/issues/10889: wrapping one
    // wide optional-field record in optional record layers should add constant
    // specialization work rather than multiplying the per-field growth.
    const allocator = std.testing.allocator;
    const flat_four = try structuralJsonMonotypeStats(allocator, 4, "Try(Str, [Missing])", .parse);
    const flat_eight = try structuralJsonMonotypeStats(allocator, 8, "Try(Str, [Missing])", .parse);

    const nested_four_source = try nestedOptionalStructuralJsonParserSource(allocator, 4);
    defer allocator.free(nested_four_source);
    const nested_four = try structuralJsonMonotypeStatsForSource(allocator, nested_four_source);

    const nested_eight_source = try nestedOptionalStructuralJsonParserSource(allocator, 8);
    defer allocator.free(nested_eight_source);
    const nested_eight = try structuralJsonMonotypeStatsForSource(allocator, nested_eight_source);

    const flat_expression_growth = flat_eight.expressions - flat_four.expressions;
    const nested_expression_growth = nested_eight.expressions - nested_four.expressions;
    if (nested_expression_growth > flat_expression_growth * 2) {
        std.debug.print(
            "nested optional JSON parser expression growth exceeded twice the flat growth: " ++
                "expressions flat {d}->{d}, nested {d}->{d}; definitions flat {d}->{d}, nested {d}->{d}\n",
            .{
                flat_four.expressions,
                flat_eight.expressions,
                nested_four.expressions,
                nested_eight.expressions,
                flat_four.definitions,
                flat_eight.definitions,
                nested_four.definitions,
                nested_eight.definitions,
            },
        );
    }
    try std.testing.expect(nested_expression_growth <= flat_expression_growth * 2);
}

test "issue 10979 flat JSON record parser growth is linear in field count" {
    const allocator = std.testing.allocator;
    const eight = try structuralJsonMonotypeStats(allocator, 8, "Str", .parse);
    const sixteen = try structuralJsonMonotypeStats(allocator, 16, "Str", .parse);
    const thirty_two = try structuralJsonMonotypeStats(allocator, 32, "Str", .parse);
    const sixty_four = try structuralJsonMonotypeStats(allocator, 64, "Str", .parse);

    const narrow_per_field = (sixteen.expressions - eight.expressions) / 8;
    const wide_per_field = (sixty_four.expressions - thirty_two.expressions) / 32;
    if (wide_per_field > narrow_per_field * 2) {
        std.debug.print(
            "flat JSON parser per-field Monotype cost grew from {d} expressions per field in the 8->16 window " ++
                "to {d} in the 32->64 window (expressions {d}/{d}/{d}/{d}, locals {d}/{d}/{d}/{d})\n",
            .{
                narrow_per_field,
                wide_per_field,
                eight.expressions,
                sixteen.expressions,
                thirty_two.expressions,
                sixty_four.expressions,
                eight.locals,
                sixteen.locals,
                thirty_two.locals,
                sixty_four.locals,
            },
        );
    }
    try std.testing.expect(wide_per_field <= narrow_per_field * 2);
}

test "issue 11100 flat JSON record parser peak allocation is linear in field count" {
    // Repro for https://github.com/roc-lang/roc/issues/11100.
    // Peak live requested bytes are deterministic allocator accounting, not
    // wall time. A whole-pipeline peak is the maximum of several phases, so
    // compare adjacent totals: subtracting them becomes invalid when the
    // dominating phase changes between input sizes. A doubling may use at
    // most three times the memory, allowing 50% per-field variance while
    // still rejecting the issue's greater-than-fourfold 16-to-32 growth.
    const sizes = [_]usize{ 8, 16, 32 };
    var peaks: [sizes.len]usize = undefined;
    for (sizes, &peaks) |field_count, *peak| {
        peak.* = try structuralJsonLirPeakBytes(field_count);
    }

    if (peaks[1] > peaks[0] * 3 or peaks[2] > peaks[1] * 3) {
        std.debug.print(
            "flat JSON parser peak allocation grew nonlinearly: " ++
                "{d}/{d}/{d} fields used {d}/{d}/{d} peak bytes\n",
            .{ sizes[0], sizes[1], sizes[2], peaks[0], peaks[1], peaks[2] },
        );
    }
    try std.testing.expect(peaks[1] <= peaks[0] * 3);
    try std.testing.expect(peaks[2] <= peaks[1] * 3);
}

test "issue 10979 flat JSON record parser ARC growth is linear in field count" {
    const allocator = std.testing.allocator;
    const four = try structuralJsonLirStats(allocator, 4, "Str", .parse);
    const eight = try structuralJsonLirStats(allocator, 8, "Str", .parse);
    const sixteen = try structuralJsonLirStats(allocator, 16, "Str", .parse);

    const narrow_per_field = (eight.reference_counting - four.reference_counting) / 4;
    const wide_per_field = (sixteen.reference_counting - eight.reference_counting) / 8;
    const narrow_statements_per_field = (eight.statements - four.statements) / 4;
    const wide_statements_per_field = (sixteen.statements - eight.statements) / 8;
    if (wide_per_field * 2 > narrow_per_field * 3 or
        wide_statements_per_field * 2 > narrow_statements_per_field * 3)
    {
        std.debug.print(
            "flat JSON parser per-field ARC cost grew from {d} statements per field in the 4->8 window " ++
                "to {d} in the 8->16 window; total LIR grew from {d} to {d} statements per field " ++
                "(RC statements {d}/{d}/{d}, decrefs {d}/{d}/{d}, conditional {d}/{d}/{d}, total statements {d}/{d}/{d})\n",
            .{
                narrow_per_field,
                wide_per_field,
                narrow_statements_per_field,
                wide_statements_per_field,
                four.reference_counting,
                eight.reference_counting,
                sixteen.reference_counting,
                four.decrefs,
                eight.decrefs,
                sixteen.decrefs,
                four.conditional_decrefs,
                eight.conditional_decrefs,
                sixteen.conditional_decrefs,
                four.statements,
                eight.statements,
                sixteen.statements,
            },
        );
    }
    try std.testing.expect(wide_per_field * 2 <= narrow_per_field * 3);
    try std.testing.expect(wide_statements_per_field * 2 <= narrow_statements_per_field * 3);
}

test "issue 11910 boxy JSON record parser lowers each field's value parser once" {
    // The `Field`, `TryField`, and `TryFieldCaseless` events all select a
    // field and then parse its value; each field's value parser is one join
    // they jump to. A field adds three calls: construction-time renaming,
    // the one value parser, and the format's missing_field on the cold
    // absent-field path. No event duplicates the value parser.
    const allocator = std.testing.allocator;
    const four = (try boxyStructuralJsonParserCounts(allocator, 4, 1)).calls;
    const eight = (try boxyStructuralJsonParserCounts(allocator, 8, 1)).calls;
    try std.testing.expectEqual(@as(usize, 3 * 4), eight - four);
}

test "issue 11910 boxy JSON parses of one shape share its generated parser" {
    // The checker interns the two `Json.parse` contracts for `Shape` to one
    // identity, so both functions call one generated runtime parser: the
    // second function adds the same calls however wide the record is, rather
    // than a second value parser per field.
    const allocator = std.testing.allocator;
    const narrow_second = (try boxyStructuralJsonParserCounts(allocator, 4, 2)).calls - (try boxyStructuralJsonParserCounts(allocator, 4, 1)).calls;
    const wide_second = (try boxyStructuralJsonParserCounts(allocator, 8, 2)).calls - (try boxyStructuralJsonParserCounts(allocator, 8, 1)).calls;
    try std.testing.expectEqual(narrow_second, wide_second);
}

test "boxy root that parses JSON directly receives its codec evidence" {
    // `main`'s scheme captures the codec requirement of its `Json.parse`
    // call. A root has no caller, so its checked root evidence supplies it.
    const allocator = std.testing.allocator;
    var compiled = try helpers.compileForTarget(
        allocator,
        std.testing.io,
        .module,
        \\Shape : {
        \\    f0 : Str,
        \\    f1 : Str,
        \\}
        \\
        \\main : Str -> Try(Shape, [InvalidJson(Str)])
        \\main = |json| Json.parse(json)
    ,
        &.{},
        .native,
        .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin(), .strategy = .boxy },
    );
    defer compiled.deinit(allocator);
    try std.testing.expect(compiled.lowered.view.store.getProcSpecs().len != 0);
}

/// How many tags the boxy lowering of module `source` builds through a
/// descriptor.
fn boxyDynamicTags(allocator: Allocator, source: []const u8) TestError!usize {
    var compiled = try helpers.compileForTarget(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin(), .strategy = .boxy },
    );
    defer compiled.deinit(allocator);
    const store = compiled.lowered.view.store;
    var dynamic_tags: usize = 0;
    for (store.getCFStmts()) |stmt| {
        if (stmt == .dyn and store.stmtRow(stmt.dyn.data) == .tag) dynamic_tags += 1;
    }
    return dynamic_tags;
}

test "issue 13505: boxy builds a record-field step lambda's tag at the construction's layout" {
    // `step` is written directly as the record field, so it generalizes over
    // its tag union's extension, but its one instantiation is the
    // construction edge. Lowered with its own variables bound to that edge's
    // types, every `Next` and `Done` it returns has a fixed layout, so no
    // variant is built through a descriptor.
    try std.testing.expectEqual(@as(usize, 0), try boxyDynamicTags(std.testing.allocator,
        \\Counter :: { step : () -> [Next(U64, Counter), Done] }.{
        \\    count : U64, U64 -> Counter
        \\    count = |i, n| Counter.{ step: || if i >= n Done else Next(i, Counter.count(i + 1, n)) }
        \\}
        \\
        \\sum_all : Counter, U64 -> U64
        \\sum_all = |c, acc|
        \\    match (c.step)() {
        \\        Next(x, rest) => sum_all(rest, acc + x)
        \\        Done => acc
        \\    }
        \\
        \\main : U64 -> U64
        \\main = |n| sum_all(Counter.count(0, n), 0)
    ));
}

test "issue 14358: boxy builds a record-field lambda's tag at a fixed layout beside a nominal argument" {
    // The construction gives `pick`'s argument, an open record in its own
    // scheme, the nominal type `Pad`, which the body reads through its
    // descriptor. The returned tag union shares no variable with it, so its
    // tags are built at the layout the construction fixes.
    try std.testing.expectEqual(@as(usize, 0), try boxyDynamicTags(std.testing.allocator,
        \\Pad := { z : U8, w : U64 }
        \\
        \\Picker :: { pick : Pad -> [Some(U64), Nothing] }.{
        \\    over : U64 -> Picker
        \\    over = |n| Picker.{ pick: |p| if p.w >= n Some(p.w) else Nothing }
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    pad : Pad
        \\    pad = { z: 1, w: n }
        \\    match (Picker.over(3).pick)(pad) {
        \\        Some(x) => x
        \\        Nothing => 0
        \\    }
        \\}
    ));
}

test "issue 11910 boxy JSON record encoder callbacks capture only the names they use" {
    // A string field's value thunk captures no field names, so packing the
    // thunks retains a constant number of values per field rather than every
    // name of the record.
    const allocator = std.testing.allocator;
    const four = try boxyStructuralJsonEncoderIncrefs(allocator, 4);
    const eight = try boxyStructuralJsonEncoderIncrefs(allocator, 8);
    const sixteen = try boxyStructuralJsonEncoderIncrefs(allocator, 16);
    if (2 * (eight - four) != sixteen - eight) {
        std.debug.print("boxy JSON encoder increfs: 4 fields {d}, 8 fields {d}, 16 fields {d}\n", .{ four, eight, sixteen });
    }
    try std.testing.expectEqual(2 * (eight - four), sixteen - eight);
}

test "issue 11910 boxy JSON record parser releases its fields once on error" {
    // Every error inside the record loop jumps to one error join that retains
    // the field names and payload slots, so their releases exist once rather
    // than at each fallible call: the program's releases grow linearly with
    // the record's width.
    const allocator = std.testing.allocator;
    const four = (try boxyStructuralJsonParserCounts(allocator, 4, 1)).releases;
    const eight = (try boxyStructuralJsonParserCounts(allocator, 8, 1)).releases;
    const sixteen = (try boxyStructuralJsonParserCounts(allocator, 16, 1)).releases;
    try std.testing.expectEqual(2 * (eight - four), sixteen - eight);
}

test "issue 10979 shared JSON record continuations preserve field semantics" {
    const allocator = std.testing.allocator;
    const source =
        \\Shape : { f0 : Str, f1 : Str }
        \\
        \\main : Bool
        \\main = {
        \\    duplicate : Try(Shape, [InvalidJson(Str)])
        \\    duplicate = Json.parse("{ \"f0\": \"first\", \"f1\": \"middle\", \"f0\": \"last\" }")
        \\    missing : Try(Shape, [InvalidJson(Str)])
        \\    missing = Json.parse("{ \"f0\": \"only\" }")
        \\    invalid : Try(Shape, [InvalidJson(Str)])
        \\    invalid = Json.parse("{ \"f0\": \"started\", ")
        \\    duplicate_ok = match duplicate {
        \\        Ok(record) => record.f0 == "last" and record.f1 == "middle"
        \\        Err(_) => False
        \\    }
        \\    missing_ok = match missing {
        \\        Err(InvalidJson(message)) => message == "Missing field: f1"
        \\        _ => False
        \\    }
        \\    invalid_ok = match invalid {
        \\        Err(InvalidJson(_)) => True
        \\        _ => False
        \\    }
        \\    duplicate_ok and missing_ok and invalid_ok
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("True", output);
}

test "issue 10121 structural JSON helper sharing survives LIR lowering" {
    const allocator = std.testing.allocator;
    const encoder_one = try structuralJsonLirStats(allocator, 1, "Try(Str, [Missing])", .encode);
    const encoder_two = try structuralJsonLirStats(allocator, 2, "Try(Str, [Missing])", .encode);
    const parser_one = try structuralJsonLirStats(allocator, 1, "{ bar : Str, count : U64 }", .parse);

    const encoder_is_linear = encoder_two.procedures <= encoder_one.procedures * 2 and
        encoder_two.statements <= encoder_one.statements * 2 and
        encoder_two.locals <= encoder_one.locals * 2;
    const parser_within_budget = parser_one.procedures < 4096 and
        parser_one.statements < 65536 and
        parser_one.locals < 65536;
    if (!encoder_is_linear or !parser_within_budget) {
        std.debug.print(
            "structural JSON LIR exceeded smoke-test bounds: encoder " ++
                "procs {d}->{d}, stmts {d}->{d}, locals {d}->{d}; parser " ++
                "procs {d}, stmts {d}, locals {d}\n",
            .{
                encoder_one.procedures,
                encoder_two.procedures,
                encoder_one.statements,
                encoder_two.statements,
                encoder_one.locals,
                encoder_two.locals,
                parser_one.procedures,
                parser_one.statements,
                parser_one.locals,
            },
        );
    }
    try std.testing.expect(encoder_is_linear);
    try std.testing.expect(parser_within_budget);
}

test "issue 10121 shared JSON helpers preserve optional nested round trips" {
    const allocator = std.testing.allocator;
    const source =
        \\Shape : {
        \\    item : Try({ bar : Str, count : U64 }, [Missing]),
        \\}
        \\
        \\main : Bool
        \\main = {
        \\    ok_original : Shape
        \\    ok_original = {
        \\        item: Ok({ bar: "one", count: 1 }),
        \\    }
        \\    missing_original : Shape
        \\    missing_original = {
        \\        item: Err(Missing),
        \\    }
        \\
        \\    ok_encoded = Json.to_str(ok_original)
        \\    missing_encoded = Json.to_str(missing_original)
        \\    ok_parsed : Try(Shape, [InvalidJson(Str)])
        \\    ok_parsed = Json.parse(ok_encoded)
        \\    missing_parsed : Try(Shape, [InvalidJson(Str)])
        \\    missing_parsed = Json.parse(missing_encoded)
        \\
        \\    ok_round_trips =
        \\        match ok_parsed {
        \\            Ok(value) => Json.to_str(value) == ok_encoded
        \\            Err(_) => False
        \\        }
        \\    missing_round_trips =
        \\        match missing_parsed {
        \\            Ok(value) => Json.to_str(value) == missing_encoded
        \\            Err(_) => False
        \\        }
        \\    ok_round_trips and missing_round_trips
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("True", output);
}

test "issue 9802 same-type map2 specialization counters are bounded" {
    const allocator = std.testing.allocator;
    const source =
        \\Boxed(a) := [Boxed(a)]
        \\
        \\const : a -> Boxed(a)
        \\const = |value| Boxed(value)
        \\
        \\map2 : Boxed(a), Boxed(b), (a, b -> c) -> Boxed(c)
        \\map2 = |Boxed(left), Boxed(right), f| Boxed(f(left, right))
        \\
        \\unwrap : Boxed(a) -> a
        \\unwrap = |Boxed(value)| value
        \\
        \\main : I64
        \\main = {
        \\    v0 = const(0)
        \\    v1 = map2(v0, const(1), |a, b| a + b)
        \\    v2 = map2(v1, const(2), |a, b| a + b)
        \\    v3 = map2(v2, const(3), |a, b| a + b)
        \\    v4 = map2(v3, const(4), |a, b| a + b)
        \\    v5 = map2(v4, const(5), |a, b| a + b)
        \\    v6 = map2(v5, const(6), |a, b| a + b)
        \\    v7 = map2(v6, const(7), |a, b| a + b)
        \\    v8 = map2(v7, const(8), |a, b| a + b)
        \\    unwrap(v8)
        \\}
    ;

    try expectMonotypeSpecializationCountersWithin(try monotypeCountersForModule(allocator, source), .{
        // The eight scalar `plus` method calls are producer-authored low-level
        // operations, so direct publication emits them without procedure
        // specialization requests.
        .template_requests = 19,
        .template_hits = 15,
        .template_misses = 4,
        .nested_requests = 16,
        .nested_hits = 8,
        .nested_misses = 8,
        .template_lookup_candidates = 0,
        .nested_lookup_candidates = 0,
        .specialization_type_digest_requests = 73,
        .max_specialization_type_digest_cache_hits = 160,
        .max_specialization_type_digest_cache_misses = 160,
        .max_specialization_type_digest_nodes_visited = 160,
        .exact_type_checks = 0,
        // A template miss relates its open interface through a summarized
        // expansion, which instantiates the template's root on detached
        // copies of the request.
        .nominal_backing_reuses = 10,
        // Each direct call instantiates its callee's checked type once per
        // body and shares that request across its result-type queries and
        // its own lowering.
        .nominal_backing_instantiations = 25,
    });
}

test "adjacent expect roots remain isolated and ordered" {
    const allocator = std.testing.allocator;
    const source =
        \\identity : a -> a
        \\identity = |value| value
        \\
        \\expect identity(1) == 1
        \\expect identity(2) == 2
        \\
        \\main = 0
    ;

    var lowered = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .root_selection = .test_expects,
    });
    defer lowered.deinit(allocator);

    const roots = lowered.mono.rootsView();
    try std.testing.expectEqual(@as(usize, 2), roots.len);
    try std.testing.expect(roots[0].def != roots[1].def);

    var root_index: usize = 0;
    for (lowered.resources.checked_artifact.root_requests.requests.items()) |request| {
        if (request.kind != .test_expect) continue;
        try std.testing.expectEqual(request.order, roots[root_index].request.order);
        root_index += 1;
    }
    try std.testing.expectEqual(roots.len, root_index);
}

test "deferred specialization bodies queue once and drain at the wave boundary" {
    const allocator = std.testing.allocator;
    // Two isolated roots request the same identity(I64) specialization: the
    // first symbolic request reserves and queues its body, the second reuses
    // the reservation, and the Str request queues a distinct body. The wave
    // drain then executes every queued body exactly once.
    const source =
        \\identity : a -> a
        \\identity = |value| value
        \\
        \\expect identity(1) == 1
        \\expect identity("shared") == "shared"
        \\expect identity(2) == 2
        \\
        \\main = 0
    ;

    var diagnostics = MonoLower.Diagnostics{};
    var lowered = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .diagnostics = &diagnostics,
        .root_selection = .test_expects,
    });
    defer lowered.deinit(allocator);

    try std.testing.expect(diagnostics.body.spec_jobs_enqueued >= 2);
    try std.testing.expectEqual(diagnostics.body.spec_jobs_enqueued, diagnostics.body.spec_jobs_executed);
    try std.testing.expectEqual(@as(u64, 0), diagnostics.body.spec_jobs_skipped_ready);
    try std.testing.expectEqual(diagnostics.body.spec_jobs_executed, diagnostics.body.spec_job_shards_lowered);
    try std.testing.expectEqual(diagnostics.body.spec_job_shards_lowered, diagnostics.body.spec_job_shards_committed);
    try std.testing.expect(diagnostics.body.deferred_template_reuses >= 1);
}

test "specialization scheduling is deterministic across repeat runs" {
    const allocator = std.testing.allocator;
    const source =
        \\add_twice : I64 -> I64
        \\add_twice = |value| value + value
        \\
        \\pick : a, a -> a
        \\pick = |first, _second| first
        \\
        \\expect add_twice(pick(3.I64, 4.I64)) == 6
        \\expect pick("left", "right") == "left"
        \\
        \\main = 0
    ;

    var first_diagnostics = MonoLower.Diagnostics{};
    var first = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .diagnostics = &first_diagnostics,
        .root_selection = .test_expects,
    });
    defer first.deinit(allocator);

    var second_diagnostics = MonoLower.Diagnostics{};
    var second = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .diagnostics = &second_diagnostics,
        .root_selection = .test_expects,
    });
    defer second.deinit(allocator);

    // Same logical schedule: identical record order, ids, digests, and
    // statuses, identical root order, and identical work counts.
    const first_specs = first.mono.specsView();
    const second_specs = second.mono.specsView();
    try std.testing.expectEqual(first_specs.len, second_specs.len);
    for (first_specs, second_specs) |lhs, rhs| {
        try std.testing.expectEqual(lhs.fn_id, rhs.fn_id);
        try std.testing.expectEqual(lhs.status, rhs.status);
        try std.testing.expect(std.mem.eql(
            u8,
            lhs.identity.request_fn_ty_digest.bytes[0..],
            rhs.identity.request_fn_ty_digest.bytes[0..],
        ));
        try std.testing.expect(std.mem.eql(
            u8,
            lhs.solved_fn_ty_digest.bytes[0..],
            rhs.solved_fn_ty_digest.bytes[0..],
        ));
    }
    const first_roots = first.mono.rootsView();
    const second_roots = second.mono.rootsView();
    try std.testing.expectEqual(first_roots.len, second_roots.len);
    for (first_roots, second_roots) |lhs, rhs| {
        try std.testing.expectEqual(lhs.def, rhs.def);
    }
    try std.testing.expectEqual(first.mono.fnCount(), second.mono.fnCount());
    try std.testing.expectEqual(first.mono.defCount(), second.mono.defCount());
    try std.testing.expectEqual(first.mono.exprCount(), second.mono.exprCount());
    inline for (@typeInfo(@TypeOf(first_diagnostics.body)).@"struct".field_names) |field_name| {
        try std.testing.expectEqual(
            @field(first_diagnostics.body, field_name),
            @field(second_diagnostics.body, field_name),
        );
    }
}

test "interface summaries relocate across bodies and executor lanes" {
    const allocator = std.testing.allocator;
    const TaskExecutor = base.post_check_task_executor;
    const Executor = struct {
        allocator: Allocator,
        next_lane: usize,
        pending: [2]TaskExecutor.Completion = undefined,
        pending_len: usize = 0,
        lane_states: [2]TaskExecutor.LaneState = .{
            TaskExecutor.LaneState.init(std.testing.allocator),
            TaskExecutor.LaneState.init(std.testing.allocator),
        },

        fn deinit(self: *@This()) void {
            for (&self.lane_states) |*state| state.deinit();
        }

        fn begin(context: *anyopaque) std.mem.Allocator.Error!*anyopaque {
            const self: *@This() = @ptrCast(@alignCast(context));
            std.debug.assert(self.pending_len == 0);
            return context;
        }

        fn submit(context: *anyopaque, _: *anyopaque, task: TaskExecutor.Task) Allocator.Error!void {
            const self: *@This() = @ptrCast(@alignCast(context));
            const lane = self.next_lane;
            self.next_lane = (lane + 1) % 2;
            self.pending[self.pending_len] = .{
                .id = task.id,
                .worker_id = lane,
                .value = task.run(task.context, .{
                    .id = lane,
                    .allocator = self.allocator,
                    .scratch = self.allocator,
                    .lane_state = &self.lane_states[lane],
                }),
            };
            self.pending_len += 1;
        }

        fn receive(context: *anyopaque, _: *anyopaque) TaskExecutor.Completion {
            const self: *@This() = @ptrCast(@alignCast(context));
            self.pending_len -= 1;
            return self.pending[self.pending_len];
        }

        fn tryReceive(_: *anyopaque, _: *anyopaque) ?TaskExecutor.Completion {
            return null;
        }

        fn end(context: *anyopaque, _: *anyopaque) void {
            const self: *@This() = @ptrCast(@alignCast(context));
            std.debug.assert(self.pending_len == 0);
        }

        fn executor(self: *@This()) TaskExecutor.Executor {
            return .{
                .context = self,
                .worker_count = 2,
                .lane_count = 2,
                .beginFn = begin,
                .submitFn = submit,
                .receiveFn = receive,
                .tryReceiveFn = tryReceive,
                .endFn = end,
            };
        }
    };
    const source =
        \\inner : a -> List(a)
        \\inner = |x| [x]
        \\leaf : a -> List(a)
        \\leaf = |x| inner(x)
        \\left : a -> List(a)
        \\left = |x| leaf(x)
        \\right : a -> List(a)
        \\right = |x| leaf(x)
        \\main : Str -> (List(Str), List(Str))
        \\main = |s| (left(s), right(s))
    ;
    var first_executor = Executor{ .allocator = allocator, .next_lane = 0 };
    defer first_executor.deinit();
    var second_executor = Executor{ .allocator = allocator, .next_lane = 1 };
    defer second_executor.deinit();
    var first_diagnostics: MonoLower.Diagnostics = .{};
    var second_diagnostics: MonoLower.Diagnostics = .{};
    var first = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .diagnostics = &first_diagnostics,
        .post_check_executor = first_executor.executor(),
    });
    defer first.deinit(allocator);
    var second = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .diagnostics = &second_diagnostics,
        .post_check_executor = second_executor.executor(),
    });
    defer second.deinit(allocator);
    try std.testing.expect(first_diagnostics.specialization.interface_summary_hits > 0);
    try std.testing.expect(first_diagnostics.specialization.interface_summary_expansions > 0);
    try std.testing.expect(first.mono.types.digest_stats == null);
    const first_specs = first.mono.specsView();
    const second_specs = second.mono.specsView();
    try std.testing.expectEqual(first_specs.len, second_specs.len);
    for (first_specs, second_specs) |lhs, rhs| {
        try std.testing.expectEqual(lhs.fn_id, rhs.fn_id);
        try std.testing.expectEqual(lhs.status, rhs.status);
        try std.testing.expectEqual(lhs.identity.request_fn_ty_digest, rhs.identity.request_fn_ty_digest);
        try std.testing.expectEqual(lhs.solved_fn_ty_digest, rhs.solved_fn_ty_digest);
    }
}

test "issue 11326 callers of a closed procedure do not pay for its body" {
    // Repro for https://github.com/roc-lang/roc/issues/11326: a procedure
    // whose checked signature has no quantified variables has a complete
    // specialization interface already, so requesting it must not replay its
    // body's relations inside the caller's graph. Adding callers of one shared
    // closed procedure therefore costs the same Monotype graph work whether
    // that procedure's body is trivial or large.
    const allocator = std.testing.allocator;
    const light_four = try closedCalleeCallersGraphNodes(allocator, 4, .light);
    const light_eight = try closedCalleeCallersGraphNodes(allocator, 8, .light);
    const heavy_four = try closedCalleeCallersGraphNodes(allocator, 4, .heavy);
    const heavy_eight = try closedCalleeCallersGraphNodes(allocator, 8, .heavy);

    const light_per_four_callers = light_eight - light_four;
    const heavy_per_four_callers = heavy_eight - heavy_four;
    if (heavy_per_four_callers != light_per_four_callers) {
        std.debug.print(
            "four more callers of a closed procedure created {d} graph nodes when its body was trivial " ++
                "but {d} when its body was large (totals: trivial {d}->{d}, large {d}->{d})\n",
            .{ light_per_four_callers, heavy_per_four_callers, light_four, light_eight, heavy_four, heavy_eight },
        );
    }
    try std.testing.expectEqual(light_per_four_callers, heavy_per_four_callers);
}

const ClosedCalleeBody = enum { light, heavy };

fn closedCalleeCallersGraphNodes(allocator: Allocator, callers: usize, body: ClosedCalleeBody) TestError!u64 {
    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "Page : { title : Str, body : Str, count : U64, tags : List(Str) }\n");
    try source.appendSlice(allocator, "page : Str, U64 -> Str\n");
    switch (body) {
        .light => try source.appendSlice(allocator, "page = |name, _n| name\n"),
        .heavy => try source.appendSlice(allocator,
            \\page = |name, n| {
            \\    body = match n {
            \\        0 => "zero"
            \\        1 => "one ${name}"
            \\        _ => "many ${name} ${n.to_str()}"
            \\    }
            \\    tags = List.map([name, "p"], |t| Str.concat(t, "!"))
            \\    record : Page
            \\    record = { title: "page", body: body, count: n + 1, tags: tags }
            \\    "${record.title}|${record.body}|${record.count.to_str()}|${Str.join_with(record.tags, ",")}"
            \\}
            \\
        ),
    }
    for (0..callers) |index| {
        try source.print(allocator, "caller_{d} : Str, U64 -> Str\ncaller_{d} = |name, n| page(name, n + {d})\n", .{ index, index, index });
    }
    try source.appendSlice(allocator, "main : Str -> List(Str)\nmain = |name| [");
    for (0..callers) |index| {
        if (index != 0) try source.appendSlice(allocator, ", ");
        try source.print(allocator, "caller_{d}(name, {d})", .{ index, index });
    }
    try source.appendSlice(allocator, "]\n");

    var diagnostics: MonoLower.Diagnostics = .{};
    var lowered = try lowerMonotypeModuleWithOptions(allocator, source.items, .{ .diagnostics = &diagnostics });
    defer lowered.deinit(allocator);
    return diagnostics.graph.nodes_created;
}

test "issue 10529 ten-level open Try chain with inline callback stays bounded" {
    const allocator = std.testing.allocator;
    for ([_]usize{ 6, 8, 10 }) |depth| {
        const counters = try openTryChainCounters(allocator, depth);
        // Preserve the original ten-level limits while also checking shorter
        // chains. Complete method contracts belong in reusable summaries;
        // applying them before every cache lookup repeats transitive work.
        if (counters.template_misses > 8 * depth or counters.nominal_backing_instantiations > 310 * depth) {
            std.debug.print("Try chain depth {d}: {d} nominal backings, {d} template misses\n", .{ depth, counters.nominal_backing_instantiations, counters.template_misses });
        }
        try std.testing.expect(counters.template_misses <= 8 * depth);
        try std.testing.expect(counters.nominal_backing_instantiations <= 310 * depth);
    }
}

fn openTryChainCounters(allocator: Allocator, depth: usize) TestError!MonoLower.SpecializationCounters {
    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "take0 = |b| Ok({ val: b.get(0).map_err(|_| End)?, rest: b.drop_first(1) })\n");
    for (1..depth) |level| {
        try source.print(allocator, "take{d} = |b| Ok({{ val: take{d}(b)?.val, rest: take{d}(b)?.rest }})\n", .{ level, level - 1, level - 1 });
    }
    try source.print(allocator, "main : {{}} -> Try({{ val : U8, rest : List(U8) }}, [End, ..])\nmain = |_| take{d}([1, 2, 3])\n", .{depth - 1});
    return monotypeCountersForModule(allocator, source.items);
}

test "independent same-name helper requirements lower separately" {
    const allocator = std.testing.allocator;
    const source =
        \\take0 = |b| {
        \\    to_end = |_| End
        \\    Ok({ val: b.get(0).map_err(to_end)?, rest: b.drop_first(1) })
        \\}
        \\take1 = |b| Ok({ val: take0(b)?.val, rest: take0(b)?.rest })
        \\take2 = |b| Ok({ val: take1(b)?.val, rest: take1(b)?.rest })
        \\take3 = |b| Ok({ val: take2(b)?.val, rest: take2(b)?.rest })
        \\take4 = |b| Ok({ val: take3(b)?.val, rest: take3(b)?.rest })
        \\
        \\main : {} -> Try({ val : U8, rest : List(U8) }, [End, ..])
        \\main = |_| take4([1, 2, 3])
    ;

    _ = try monotypeCountersForModule(allocator, source);
}

test "independent same-name method requirements specialize separately" {
    const allocator = std.testing.allocator;
    const source =
        \\f1 = |list| list.map(|item| U32.to_u64(item))
        \\f2 = |list| list.map(|item| U32.to_u128(item))
        \\g = |list| (f1(list), f2(list))
        \\
        \\main : {} -> (List(U64), List(U128))
        \\main = |_| g([1.U32, 2.U32])
    ;

    _ = try monotypeCountersForModule(allocator, source);
}

test "independent same-name iterator requirements specialize separately" {
    const allocator = std.testing.allocator;
    // Empty.iter quantifies its element beyond the dispatcher, so the two
    // loops instantiate the shared iter evidence at different element types.
    const source =
        \\Empty := [E].{
        \\    iter : Empty -> Iter(item)
        \\    iter = |_| List.iter([])
        \\}
        \\
        \\g = |e| {
        \\    var $a = 0.U64
        \\    for x in e {
        \\        $a = $a + x
        \\    }
        \\    var $b = 0.U128
        \\    for x in e {
        \\        $b = $b + x
        \\    }
        \\    ($a, $b)
        \\}
        \\
        \\main : {} -> (U64, U128)
        \\main = |_| g(Empty.E)
    ;

    _ = try monotypeCountersForModule(allocator, source);
}

test "specialization interface replay follows returned local functions through wrappers" {
    const allocator = std.testing.allocator;
    const source =
        \\mk = |f| {
        \\    show = || f({}).map_err(|_| ShowFailed)
        \\    show
        \\}
        \\
        \\wrap = |f| mk(f)
        \\
        \\main : {} -> Try({}, [ShowFailed])
        \\main = |_| {
        \\    f : {} -> Try({}, [Empty])
        \\    f = |_| Ok({})
        \\    wrap(f)()
        \\}
    ;

    _ = try monotypeCountersForModule(allocator, source);
}

test "specialization interface replay keeps unequal generic requests through local dependencies distinct" {
    const allocator = std.testing.allocator;
    const source =
        \\id = |value| value
        \\
        \\make = |value| {
        \\    get = || id(value)
        \\    get
        \\}
        \\
        \\pair = |left, right| {
        \\    left: make(left)(),
        \\    right: make(right)(),
        \\}
        \\
        \\main : {} -> { left : U64, right : Str }
        \\main = |_| pair(1, "one")
    ;

    _ = try monotypeCountersForModule(allocator, source);
}

test "issue 9802 growing-structural map2 specialization counters are bounded" {
    const allocator = std.testing.allocator;
    const source =
        \\Boxed(a) := [Boxed(a)]
        \\
        \\const : a -> Boxed(a)
        \\const = |value| Boxed(value)
        \\
        \\map2 : Boxed(a), Boxed(b), (a, b -> c) -> Boxed(c)
        \\map2 = |Boxed(left), Boxed(right), f| Boxed(f(left, right))
        \\
        \\unwrap : Boxed(a) -> a
        \\unwrap = |Boxed(value)| value
        \\
        \\main : I64
        \\main = {
        \\    v0 = const(0)
        \\    v1 = map2(v0, const(1), |acc, n| { acc, n1: n })
        \\    v2 = map2(v1, const(2), |acc, n| { acc, n2: n })
        \\    v3 = map2(v2, const(3), |acc, n| { acc, n3: n })
        \\    v4 = map2(v3, const(4), |acc, n| { acc, n4: n })
        \\    v5 = map2(v4, const(5), |acc, n| { acc, n5: n })
        \\    v6 = map2(v5, const(6), |acc, n| { acc, n6: n })
        \\    unwrap(v6).n6
        \\}
    ;

    try expectMonotypeSpecializationCountersWithin(try monotypeCountersForModule(allocator, source), .{
        .template_requests = 15,
        .template_hits = 5,
        .template_misses = 10,
        .nested_requests = 12,
        .nested_hits = 6,
        .nested_misses = 6,
        .template_lookup_candidates = 0,
        .nested_lookup_candidates = 0,
        .specialization_type_digest_requests = 69,
        .max_specialization_type_digest_cache_hits = 320,
        .max_specialization_type_digest_cache_misses = 360,
        .max_specialization_type_digest_nodes_visited = 360,
        .exact_type_checks = 0,
        // A template's interface relations' summarized expansion
        // instantiates its root once per summary, and summaries are keyed by
        // template rather than by each call site's spelling
        // of the callee's type. The `unwrap(v6)` request is shaped by demand
        // (design.md "Specialization By Demand"): `unwrap` demands only the
        // layout of its payload, so the record becomes its tuple
        // representative, and instantiating the template's root at that
        // substitution adds one nominal backing instantiation. `const` and
        // `map2` are not shaped: a scalar is its own representative, and
        // `map2`'s function argument demands all of every variable.
        .nominal_backing_reuses = 31,
        .nominal_backing_instantiations = 59,
    });
}

test "imported and local generic specialization counters reuse closed types" {
    const allocator = std.testing.allocator;
    const util_module =
        \\Util := [].{
        \\    identity : a -> a
        \\    identity = |value| value
        \\}
    ;
    const source =
        \\import Util
        \\
        \\Boxed(a) := [Boxed(a)]
        \\
        \\local_identity : a -> a
        \\local_identity = |value| value
        \\
        \\main : { imported_a : Boxed(U64), imported_b : Boxed(U64), local_a : Boxed(U64), local_b : Boxed(U64) }
        \\main = {
        \\    value = Boxed(1)
        \\    {
        \\        imported_a: Util.identity(value),
        \\        imported_b: Util.identity(value),
        \\        local_a: local_identity(value),
        \\        local_b: local_identity(value),
        \\    }
        \\}
    ;

    const counters = try monotypeCountersForModuleWithImports(allocator, source, &.{
        .{ .name = "Util", .source = util_module },
    });

    try std.testing.expect(counters.template_requests >= 4);
    try std.testing.expect(counters.template_misses >= 2);
    try std.testing.expect(counters.template_hits >= 2);
    try std.testing.expect(counters.template_lookup_candidates <= counters.template_requests);
}

/// Repro source for https://github.com/roc-lang/roc/issues/10978: one
/// function body constructing a parameterized recursive nominal type
/// `construction_count` times (three constructions per generated line).
fn issue10978NodeTreeSource(allocator: Allocator, construction_count: usize) Allocator.Error![]u8 {
    var source = std.ArrayList(u8).empty;
    errdefer source.deinit(allocator);

    try source.appendSlice(allocator,
        \\Node(msg) := [Text(Str), Element(Str, List(Node(msg)))].{
        \\    text : Str -> Node(msg)
        \\    text = |s| Text(s)
        \\
        \\    el : Str, List(Node(msg)) -> Node(msg)
        \\    el = |tag, kids| Element(tag, kids)
        \\}
        \\
        \\view : Str -> List(Node(Str))
        \\view = |title| [
        \\
    );
    for (0..construction_count) |_| {
        try source.appendSlice(allocator, "    Node.el(\"p\", [Node.el(\"span\", [Node.text(title)])]),\n");
    }
    try source.appendSlice(allocator,
        \\]
        \\
        \\main : U64
        \\main = view("hi").len()
        \\
    );

    return try source.toOwnedSlice(allocator);
}

test "issue 10978 repeated recursive nominal constructions scan bounded backing instances" {
    // Repro for https://github.com/roc-lang/roc/issues/10978: check time is
    // quadratic in the number of constructions of a parameterized recursive
    // nominal type in one function body. Every construction probes the
    // per-graph nominal-backing instance cache; the candidates each probe
    // scans must stay proportional to the probe count, not to the number of
    // instances already recorded. All counts here are deterministic: when
    // the construction count doubles, linear work at most doubles them,
    // while the quadratic rescan quadruples them.
    const allocator = std.testing.allocator;

    const Counts = struct { scanned: u64, finds: u64 };
    var counts: [3]Counts = undefined;
    const sizes = [_]usize{ 8, 16, 32 };
    for (sizes, &counts) |n, *out| {
        const source = try issue10978NodeTreeSource(allocator, n);
        defer allocator.free(source);

        var diagnostics = MonoLower.Diagnostics{};
        var lowered = try lowerMonotypeModuleWithOptions(allocator, source, .{
            .diagnostics = &diagnostics,
        });
        defer lowered.deinit(allocator);

        out.* = .{
            .scanned = diagnostics.graph.nominal_backing_instances_scanned,
            .finds = diagnostics.graph.union_find_resolutions,
        };
    }

    const scan_growth_linear = counts[1].scanned <= counts[0].scanned *| 2 and
        counts[2].scanned <= counts[1].scanned *| 2;
    // Union-find pressure is the broad guard: compare growth between size
    // doublings so fixed per-module work cancels. Linear lowering doubles
    // the delta; the quadratic scan approaches quadrupling it.
    const find_growth_linear = if (counts[0].finds <= counts[1].finds and counts[1].finds <= counts[2].finds) linear: {
        const delta_small = counts[1].finds - counts[0].finds;
        const delta_large = counts[2].finds - counts[1].finds;
        break :linear delta_large <= (delta_small *| 5) / 2;
    } else false;
    if (!scan_growth_linear or !find_growth_linear) {
        std.debug.print(
            "recursive nominal construction work grew nonlinearly: " ++
                "backing instances scanned {d}->{d}->{d}, " ++
                "union-find resolutions {d}->{d}->{d}\n",
            .{
                counts[0].scanned,
                counts[1].scanned,
                counts[2].scanned,
                counts[0].finds,
                counts[1].finds,
                counts[2].finds,
            },
        );
    }
    try std.testing.expect(scan_growth_linear);
    try std.testing.expect(find_growth_linear);
}

/// The event-handler view from issue 11144, with one nested lambda per item.
fn issue11144EventHandlerViewSource(allocator: Allocator, item_count: usize) Allocator.Error![]u8 {
    var source = std.ArrayList(u8).empty;
    errdefer source.deinit(allocator);
    try source.appendSlice(allocator,
        \\Attribute(msg) := [Attr(Str, Str), On(Str, ({} -> msg))]
        \\Html(msg) := [Text(Str), Element(Str, List(Attribute(msg)), List(Html(msg)))]
        \\div : List(Attribute(msg)), List(Html(msg)) -> Html(msg)
        \\div = |attrs, children| Element("div", attrs, children)
        \\class : Str -> Attribute(msg)
        \\class = |name| Attr("class", name)
        \\text : Str -> Html(msg)
        \\text = |s| Text(s)
        \\render : Html(msg) -> Str
        \\render = |html|
        \\    match html {
        \\        Text(s) => s
        \\        Element(tag, _attrs, children) => "<${tag}>${Str.join_with(children.map(render), "")}</${tag}>"
        \\    }
        \\view : Str -> Html([Clicked(U64)])
        \\view = |s| div([class("page")], [
        \\
    );
    for (0..item_count) |index| {
        const item = try std.fmt.allocPrint(
            allocator,
            "    div([class(\"item\"), On(\"click\", |{{}}| Clicked({d}))], [text(s), text(\"{d}\")]),\n",
            .{ index + 1, index + 1 },
        );
        defer allocator.free(item);
        try source.appendSlice(allocator, item);
    }
    try source.appendSlice(allocator,
        \\])
        \\main : Str
        \\main = render(view("hi"))
        \\
    );
    return try source.toOwnedSlice(allocator);
}

test "issue 11144 nested lambdas in one large body specialize in linear work" {
    const allocator = std.testing.allocator;
    {
        const source = try issue11144EventHandlerViewSource(allocator, 2);
        defer allocator.free(source);
        var resources = try helpers.parseAndCheckProgramForProblems(
            allocator,
            .module,
            source,
            &.{},
            try sharedPrePublishedBuiltin(),
        );
        defer resources.deinit(allocator);
        const diagnostics = try resources.main.module_env.getDiagnostics();
        defer allocator.free(diagnostics);
        try std.testing.expectEqual(@as(usize, 0), resources.main.parse_ast.tokenize_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), resources.main.parse_ast.parse_diagnostics.items.len);
        try std.testing.expectEqual(@as(usize, 0), diagnostics.len);
        try std.testing.expectEqual(@as(usize, 0), resources.main.checker.problems.problems.items.len);
    }
    const Counts = struct { snapshots: u64, backing_slots: u64, lookup_probes: u64, commit_steps: u64 };
    var counts: [3]Counts = undefined;
    for ([_]usize{ 16, 32, 64 }, &counts) |n, *out| {
        const source = try issue11144EventHandlerViewSource(allocator, n);
        defer allocator.free(source);
        var diagnostics = MonoLower.Diagnostics{};
        var lowered = try lowerMonotypeModuleWithOptions(allocator, source, .{ .diagnostics = &diagnostics });
        defer lowered.deinit(allocator);
        out.* = .{
            .snapshots = diagnostics.graph.argument_class_members_snapshotted,
            .backing_slots = diagnostics.graph.structural_backing_scan_slots,
            .lookup_probes = diagnostics.body.nested_lookup_probes,
            .commit_steps = diagnostics.body.draft_commit_lookup_steps,
        };
    }
    // Compare deltas to remove fixed module work. A linear delta doubles;
    // quadratic work approaches four times the preceding delta.
    inline for (@typeInfo(Counts).@"struct".field_names) |field_name| {
        const small = @field(counts[0], field_name);
        const medium = @field(counts[1], field_name);
        const large = @field(counts[2], field_name);
        const linear = small <= medium and medium <= large and
            large - medium <= ((medium - small) *| 5) / 2;
        if (!linear) std.debug.print("issue 11144 {s} grew nonlinearly: {d}->{d}->{d}\n", .{ field_name, small, medium, large });
        try std.testing.expect(linear);
    }
}

test "closed direct method calls reuse specialization before durable key construction" {
    const allocator = std.testing.allocator;
    const one_call =
        \\Thing := [Val(U64)].{
        \\    next : Thing -> Thing
        \\    next = |Thing.Val(n)| Thing.Val(n.plus_wrap(1))
        \\}
        \\
        \\main : Thing
        \\main = Thing.Val(0).next()
    ;
    const repeated_calls =
        \\Thing := [Val(U64)].{
        \\    next : Thing -> Thing
        \\    next = |Thing.Val(n)| Thing.Val(n.plus_wrap(1))
        \\}
        \\
        \\main : Thing
        \\main = {
        \\    v0 = Thing.Val(0)
        \\    v1 = v0.next()
        \\    v2 = v1.next()
        \\    v3 = v2.next()
        \\    v4 = v3.next()
        \\    v5 = v4.next()
        \\    v6 = v5.next()
        \\    v7 = v6.next()
        \\    v7.next()
        \\}
    ;

    const one = try monotypeCountersForModule(allocator, one_call);
    const repeated = try monotypeCountersForModule(allocator, repeated_calls);
    try std.testing.expectEqual(one.template_requests, repeated.template_requests);
    try std.testing.expectEqual(one.template_misses, repeated.template_misses);
    try std.testing.expectEqual(one.specialization_type_digest_requests, repeated.specialization_type_digest_requests);
}

test "alias-heavy generic specialization count does not exceed backing types" {
    const allocator = std.testing.allocator;
    const backing_source =
        \\id : a -> a
        \\id = |value| value
        \\
        \\main : { a : U64, b : U64, c : U64, d : U64, e : U64 }
        \\main = {
        \\    x0 : U64
        \\    x0 = 1
        \\    x1 : U64
        \\    x1 = 2
        \\    x2 : U64
        \\    x2 = 3
        \\    x3 : U64
        \\    x3 = 4
        \\    {
        \\        a: id(0),
        \\        b: id(x0),
        \\        c: id(x1),
        \\        d: id(x2),
        \\        e: id(x3),
        \\    }
        \\}
    ;
    const alias_source =
        \\Alias0 : U64
        \\Alias1 : Alias0
        \\Alias2 : Alias1
        \\Alias3 : Alias2
        \\
        \\id : a -> a
        \\id = |value| value
        \\
        \\main : { a : U64, b : U64, c : U64, d : U64, e : U64 }
        \\main = {
        \\    x0 : Alias0
        \\    x0 = 1
        \\    x1 : Alias1
        \\    x1 = 2
        \\    x2 : Alias2
        \\    x2 = 3
        \\    x3 : Alias3
        \\    x3 = 4
        \\    {
        \\        a: id(0),
        \\        b: id(x0),
        \\        c: id(x1),
        \\        d: id(x2),
        \\        e: id(x3),
        \\    }
        \\}
    ;

    var backing = try lowerMonotypeModule(allocator, backing_source);
    defer backing.deinit(allocator);
    var alias = try lowerMonotypeModule(allocator, alias_source);
    defer alias.deinit(allocator);

    try std.testing.expect(alias.mono.view().specs.len <= backing.mono.view().specs.len);
}

test "nested function specializations keep equal types at different sites distinct" {
    // Each lambda captures its enclosing function's `n`, so it stays a nested
    // function of that function.
    const allocator = std.testing.allocator;
    const source =
        \\first : U64 -> U64
        \\first = |n| {
        \\    add_n = |x| x + n
        \\    add_n(n)
        \\}
        \\
        \\second : U64 -> U64
        \\second = |n| {
        \\    add_n = |x| x + n
        \\    add_n(n)
        \\}
        \\
        \\main : { first : U64, second : U64 }
        \\main = { first: first(1), second: second(2) }
    ;

    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);

    var found_distinct_sites = false;
    const nested_defs = lowered.mono.nestedDefsView();
    for (nested_defs, 0..) |lhs, lhs_index| {
        const lhs_template = lowered.mono.fnSource(lhs.fn_id);
        const lhs_site = nestedSite(lhs_template) orelse continue;
        for (nested_defs[lhs_index + 1 ..]) |rhs| {
            const rhs_template = lowered.mono.fnSource(rhs.fn_id);
            const rhs_site = nestedSite(rhs_template) orelse continue;
            if (!sameNestedSourceSite(lhs_site, rhs_site) and
                try lowered.mono.types.typeEql(&lowered.mono.names, lhs_template.mono_fn_ty, rhs_template.mono_fn_ty))
            {
                found_distinct_sites = true;
            }
        }
    }

    try std.testing.expect(found_distinct_sites);
}

test "one nested function site specializes at multiple closed function types" {
    // The lambda captures `value`, so it stays a nested function of `choose`.
    const allocator = std.testing.allocator;
    const source =
        \\choose : a -> a
        \\choose = |value| {
        \\    get = |{}| value
        \\    get({})
        \\}
        \\
        \\main : { n : U64, s : Str }
        \\main = { n: choose(1), s: choose("hi") }
    ;

    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);

    var found_same_site_distinct_types = false;
    const nested_defs = lowered.mono.nestedDefsView();
    for (nested_defs, 0..) |lhs, lhs_index| {
        const lhs_template = lowered.mono.fnSource(lhs.fn_id);
        const lhs_site = nestedSite(lhs_template) orelse continue;
        for (nested_defs[lhs_index + 1 ..]) |rhs| {
            const rhs_template = lowered.mono.fnSource(rhs.fn_id);
            const rhs_site = nestedSite(rhs_template) orelse continue;
            if (!sameNestedSourceSite(lhs_site, rhs_site)) continue;
            if (lhs_template.mono_fn_ty != rhs_template.mono_fn_ty) {
                found_same_site_distinct_types = true;
            }
        }
    }

    try std.testing.expect(found_same_site_distinct_types);
}

test "differently ordered source record rows produce normalized monotype rows" {
    const allocator = std.testing.allocator;
    const source =
        \\choose : Bool -> { a : U64, b : U64 }
        \\choose = |flag| if flag { b: 2, a: 1 } else { a: 3, b: 4 }
        \\
        \\main : { a : U64, b : U64 }
        \\main = choose(Bool.True)
    ;

    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const import_count = resources.import_artifacts.len + if (resources.borrowed_builtin_artifact == null) @as(usize, 0) else 1;
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, import_count);
    defer allocator.free(import_views);

    var view_index: usize = 0;
    if (resources.borrowed_builtin_artifact) |builtin_artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(builtin_artifact);
        view_index += 1;
    }
    for (resources.import_artifacts) |*artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(artifact);
        view_index += 1;
    }

    const modules: postcheck.Common.CheckedModules = .{
        .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
        .imports = import_views,
    };
    try modules.demandBodyIndexes();
    var mono = try postcheck.Monotype.Lower.run(
        allocator,
        modules,
        .{ .requests = resources.checked_artifact.root_requests.requests.items() },
        .{},
    );
    defer mono.deinit();

    const specs = mono.specsView();
    try std.testing.expect(specs.len > 0);
    for (specs) |spec| {
        try std.testing.expectEqual(postcheck.Monotype.Ast.SpecStatus.ready, spec.status);
    }

    const a_name = try mono.names.internRecordFieldLabel("a");
    const b_name = try mono.names.internRecordFieldLabel("b");
    var normalized_rows: usize = 0;
    const type_view = mono.types.view();
    for (type_view.types) |content| {
        const span = switch (content) {
            .record => |fields| fields,
            .primitive, .named, .tuple, .tag_union, .list, .box, .func, .erased, .zst, .hole => continue,
        };
        const fields = type_view.fieldSpan(span);
        if (fields.len != 2) continue;
        if (fields[0].name == a_name and fields[1].name == b_name) {
            normalized_rows += 1;
        } else if (fields[0].name == b_name and fields[1].name == a_name) {
            return error.TestUnexpectedResult;
        }
    }

    try std.testing.expect(normalized_rows > 0);
}

test "direct call wrapper is inlined when inline mode is enabled" {
    try expectRootDirectCallCount(
        \\callee : U64 -> U64
        \\callee = |x| x + 1
        \\
        \\wrapper : U64 -> U64
        \\wrapper = |x| callee(x)
        \\
        \\main : U64
        \\main = wrapper(41)
    , .wrappers, 0);
}

test "direct call wrapper is not inlined when inline mode is none" {
    try expectRootTargetHasCalls(
        \\callee : U64 -> U64
        \\callee = |x| x + 1
        \\
        \\wrapper : U64 -> U64
        \\wrapper = |x| callee(x)
        \\
        \\main : U64
        \\main = wrapper(41)
    , .none);
}

test "zero statement block wrapper is inlined" {
    try expectRootDirectCallCount(
        \\callee : U64 -> U64
        \\callee = |x| x + 1
        \\
        \\wrapper : U64 -> U64
        \\wrapper = |x| {
        \\    callee(x)
        \\}
        \\
        \\main : U64
        \\main = wrapper(41)
    , .wrappers, 0);
}

test "a wrapper that hands its callee a function it names stays one procedure" {
    // `sum`'s body is one call, but the function reference it passes inlines
    // the fold's loop into it, so each copy of `sum` would be a whole loop.
    try expectRootDirectCallCount(
        \\add : U64, U64 -> U64
        \\add = |a, b| a + b
        \\
        \\sum : List(U64) -> U64
        \\sum = |xs| xs.fold(0, add)
        \\
        \\main : List(U64) -> U64
        \\main = |xs| sum(xs) + sum(xs)
    , .wrappers, 2);
}

test "low level wrapper is inlined when inline mode is enabled" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\main : Str -> U64
        \\main = |str| Str.count_utf8_bytes(str)
    , .wrappers);
    defer lowered_source.deinit(allocator);

    const shape = try collectProcShape(allocator, &lowered_source.lowered, try rootProc(&lowered_source.lowered));
    try std.testing.expectEqual(@as(usize, 0), shape.direct_call_count);
    try std.testing.expectEqual(@as(usize, 1), shape.str_count_utf8_bytes_count);
}

test "issue 10851: single-use List.set helper is inlined into its loop" {
    // Repro for https://github.com/roc-lang/roc/issues/10851.
    try expectRootDirectCallCount(
        \\step : List(U64), U64 -> List(U64)
        \\step = |xs, i| {
        \\    a = xs.set(0, i) ?? xs
        \\    a.set(1, i) ?? a
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    var $xs = [0.U64, 0]
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        $xs = step($xs, $i)
        \\        $i = $i + 1
        \\    }
        \\    ($xs.get(0) ?? 0) + ($xs.get(1) ?? 0)
        \\}
    , .wrappers, 0);
}

test "single-use block helper with statements is inlined" {
    try expectInlinePlanDecision(
        \\callee : U64 -> U64
        \\callee = |x| x + 1
        \\
        \\wrapper : U64 -> U64
        \\wrapper = |x| {
        \\    y = x
        \\    callee(y)
        \\}
        \\
        \\main : U64
        \\main = wrapper(41)
    , "wrapper", true);
}

test "issue 13627 a function called with a different closure at each site stays out of line" {
    // Repro for https://github.com/roc-lang/roc/issues/13627.
    // `show` is called at three sites, each passing a boxed record whose
    // `read` is a lambda no other site passes. Every instance of `show` has
    // one call, but the program calls `show` three times, so its body must
    // stay a procedure rather than be copied into `main` at every site.
    const source =
        \\Err := [Missing(Str), Wrong(Str, I64), Short(U64)]
        \\
        \\Prep : { sql : Str, read : List(Str) -> Try(U64, Err) }
        \\
        \\reader : Str -> (List(Str) -> Try(U64, Err))
        \\reader = |tag| |rows| if rows.len() > 1000 Err(Err.Missing(tag)) else Ok(rows.len())
        \\
        \\show : Str, Box(Prep) -> Str
        \\show = |label, bp| {
        \\    p = Box.unbox(bp)
        \\    match (p.read)([label]) {
        \\        Ok(_) => "#${label} ${p.sql}"
        \\        Err(e) => "#${label} ${Str.inspect(e)}"
        \\    }
        \\}
        \\
        \\q0 : I64 -> Box(Prep)
        \\q0 = |n| Box.box({ sql: "a ${n.to_str()}", read: |rows| reader("t0")(rows) })
        \\
        \\q1 : I64 -> Box(Prep)
        \\q1 = |n| Box.box({ sql: "b ${n.to_str()}", read: |rows| reader("t1")(rows) })
        \\
        \\q2 : I64 -> Box(Prep)
        \\q2 = |n| Box.box({ sql: "c ${n.to_str()}", read: |rows| reader("t2")(rows) })
        \\
        \\main : I64 -> Str
        \\main = |n| Str.concat(Str.concat(show("q0", q0(n)), show("q1", q1(n))), show("q2", q2(n)))
    ;
    try expectInlinePlanDecision(source, "show", false);

    // With inlining enabled, `show` keeps every procedure it has without it.
    const allocator = std.testing.allocator;
    var not_inlined = try lowerModuleWithProcDebugNames(allocator, source, .none);
    defer not_inlined.deinit(allocator);
    const show_procs = countProcsNamed(&not_inlined.lowered.lir_result.store, "show");
    try std.testing.expect(show_procs > 0);

    var inlined = try lowerModuleWithProcDebugNames(allocator, source, .wrappers);
    defer inlined.deinit(allocator);
    try std.testing.expectEqual(show_procs, countProcsNamed(&inlined.lowered.lir_result.store, "show"));
}

test "multi-use block helper with statements is not inlined" {
    try expectInlinePlanDecision(
        \\helper : List(U64), U64 -> List(U64)
        \\helper = |xs, i| {
        \\    a = xs.set(0, i) ?? xs
        \\    a.set(1, i) ?? a
        \\}
        \\
        \\main : List(U64)
        \\main = {
        \\    a = helper([0.U64, 0], 1)
        \\    helper(a, 2)
        \\}
    , "helper", false);
}

test "single-use block helper nested in a multi-use wrapper is not duplicated" {
    try expectInlinePlanDecision(
        \\helper : List(U64), U64 -> List(U64)
        \\helper = |xs, i| {
        \\    a = xs.set(0, i) ?? xs
        \\    a.set(1, i) ?? a
        \\}
        \\
        \\wrapper : List(U64), U64 -> List(U64)
        \\wrapper = |xs, i| helper(xs, i)
        \\
        \\main : List(U64)
        \\main = {
        \\    a = wrapper([0.U64, 0], 1)
        \\    wrapper(a, 2)
        \\}
    , "helper", false);
}

test "a wrapper selected as a function value does not duplicate its single-use callee" {
    const allocator = std.testing.allocator;
    var source = try lowerModule(allocator,
        \\word : U64 -> Str
        \\word = |n| if n == 42 "yes" else "no"
        \\wrap = |n| word(n)
        \\other = |_| "other"
        \\main : U64 -> Str
        \\main = |n| {
        \\    f = if n > 9 wrap else other
        \\    Str.concat(f(n), f(n + 1))
        \\}
    , .wrappers);
    defer source.deinit(allocator);

    // `word` has one direct caller, but `wrap` can be selected at both calls
    // of `f`. Its comparison must not be copied into both dispatches.
    const store = &source.lowered.lir_result.store;
    var comparisons: usize = 0;
    for (0..store.procSpecCount()) |i| {
        const proc: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(i)));
        if (store.getProcSpecImmediate(proc).body == .none) continue;
        const stmts = try procStmts(allocator, store, proc);
        defer allocator.free(stmts);
        for (stmts) |id| {
            const stmt = store.getCFStmtImmediate(id);
            if (stmt.* == .assign_low_level and stmt.assign_low_level.op == .num_is_eq) comparisons += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 1), comparisons);
}

test "inlined helper locals do not leak between callable specializations" {
    // The two curried calls enter the same source body. Its local record
    // holds a callable with a different captured value in each copy.
    _ = try lowerAndRunUserIter(
        \\make = |f, captured| {
        \\    invoke = |n| f(n, captured)
        \\    bound = { invoke: invoke }
        \\    |n| (bound.invoke)(n)
        \\}
        \\main : I64
        \\main = {
        \\    left = make(|x, n| x + n, 3.I64)
        \\    right = make(|x, s| if s == "ab" x * 2 else 0, "ab")
        \\    result = left(4) * 10 + right(4)
        \\    dbg result
        \\    result
        \\}
    , .wrappers, "78");
}

test "bodies on interlocking call cycles are decided alike in every definition order" {
    // `a` and `b` call each other, and so do `b` and `c`. Which of them are
    // inlined depends on the call graph alone, never on the order the
    // program numbers them in.
    const forward =
        \\a : U64 -> U64
        \\a = |n| if n == 0 { 0 } else { b(n - 1) }
        \\
        \\b : U64 -> U64
        \\b = |n| if n == 0 { 1 } else if n == 1 { a(n - 1) } else { c(n - 1) }
        \\
        \\c : U64 -> U64
        \\c = |n| if n == 0 { 2 } else { b(n - 1) }
        \\
        \\main : U64
        \\main = a(5)
    ;
    const backward =
        \\c : U64 -> U64
        \\c = |n| if n == 0 { 2 } else { b(n - 1) }
        \\
        \\b : U64 -> U64
        \\b = |n| if n == 0 { 1 } else if n == 1 { a(n - 1) } else { c(n - 1) }
        \\
        \\a : U64 -> U64
        \\a = |n| if n == 0 { 0 } else { b(n - 1) }
        \\
        \\main : U64
        \\main = c(5)
    ;
    // Each program is the other with `a` and `c` swapped, so each function
    // is decided as its counterpart is.
    const mirrored = [_][2][]const u8{ .{ "a", "c" }, .{ "b", "b" }, .{ "c", "a" } };
    for (mirrored) |pair| {
        try std.testing.expectEqual(try inlinePlanDecision(forward, pair[0]), try inlinePlanDecision(backward, pair[1]));
    }
}

test "procedure boundary keeps a deeper single-use helper inline" {
    const source =
        \\inner : List(U64), U64 -> List(U64)
        \\inner = |xs, i| {
        \\    a = xs.set(0, i) ?? xs
        \\    a.set(1, i) ?? a
        \\}
        \\
        \\middle : List(U64), U64 -> List(U64)
        \\middle = |xs, i| {
        \\    a = inner(xs, i)
        \\    a.set(0, i) ?? a
        \\}
        \\
        \\wrapper : List(U64), U64 -> List(U64)
        \\wrapper = |xs, i| middle(xs, i)
        \\
        \\main : List(U64)
        \\main = {
        \\    a = wrapper([0.U64, 0], 1)
        \\    wrapper(a, 2)
        \\}
    ;

    try expectInlinePlanDecision(source, "middle", false);
    try expectInlinePlanDecision(source, "inner", true);
}

test "escaping single-call block helper is not inlined" {
    // The annotation makes this callable-containing data value an explicit
    // compile-time root for the inline-plan pipeline exercised by this test.
    try expectInlinePlanDecision(
        \\helper : List(U64), U64 -> List(U64)
        \\helper = |xs, i| {
        \\    a = xs.set(0, i) ?? xs
        \\    a.set(1, i) ?? a
        \\}
        \\
        \\main : (List(U64), (List(U64), U64 -> List(U64)))
        \\main = (helper([0.U64, 0], 1), helper)
    , "helper", false);
}

test "single-use block helper with return is not inlined" {
    try expectInlinePlanDecision(
        \\helper : U64 -> U64
        \\helper = |x| {
        \\    if x > 3 {
        \\        return 0
        \\    }
        \\    x + 1
        \\}
        \\
        \\main : U64
        \\main = helper(41)
    , "helper", false);
}

test "single-use block helper with nested self-call is not inlined" {
    try expectInlinePlanDecision(
        \\helper : U64 -> U64
        \\helper = |x| {
        \\    y = if x == 0 0 else helper(x - 1)
        \\    y
        \\}
        \\
        \\main : U64
        \\main = helper(41)
    , "helper", false);
}

// A body that calls a callable it reads from an argument, or from a field or
// tuple item of one, is one indirect call: a wrapper.
test "call through an argument is a wrapper" {
    try expectInlinePlanDecision(
        \\callee : U64 -> U64
        \\callee = |x| x + 1
        \\
        \\apply : (U64 -> U64), U64 -> U64
        \\apply = |fn, x| fn(x)
        \\
        \\main : U64
        \\main = apply(callee, 41)
    , "apply", true);
}

test "call through a field of an argument is a wrapper" {
    try expectInlinePlanDecision(
        \\callee : U64 -> U64
        \\callee = |x| x + 1
        \\
        \\step : { f : (U64 -> U64) }, U64 -> U64
        \\step = |r, x| (r.f)(x)
        \\
        \\main : U64
        \\main = step({ f: callee }, 41)
    , "step", true);
}

// The callee is the result of another call, not a read of an argument.
test "call through a computed callable is not a wrapper" {
    try expectInlinePlanDecision(
        \\callee : U64 -> U64
        \\callee = |x| x + 1
        \\
        \\make : {} -> (U64 -> U64)
        \\make = |_| callee
        \\
        \\apply_made : ({} -> (U64 -> U64)), U64 -> U64
        \\apply_made = |mk, x| (mk({}))(x)
        \\
        \\main : U64
        \\main = apply_made(make, 41)
    , "apply_made", false);
}

// A statement before the call is work a wrapper does not do.
test "call through an argument after a statement is not a wrapper" {
    try expectInlinePlanDecision(
        \\callee : U64 -> U64
        \\callee = |x| x + 1
        \\
        \\apply_bound : (U64 -> U64), U64 -> U64
        \\apply_bound = |fn, x| {
        \\    y = x * 2
        \\    fn(y)
        \\}
        \\
        \\main : U64
        \\main = apply_bound(callee, 41)
    , "apply_bound", false);
}

test "self-recursive direct wrapper is not inlined" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\wrapper : U64 -> U64
        \\wrapper = |x| wrapper(x)
        \\
        \\main : U64 -> U64
        \\main = |x| wrapper(x)
    , .wrappers);
    defer lowered_source.deinit(allocator);

    // The root still calls the wrapper as a separate proc (not inlined). The
    // wrapper's own self-call is gone: the TRMC pass rewrote it into a tail
    // jump, recorded as a TCE transform.
    const target = try rootDirectCallTarget(allocator, &lowered_source.lowered);
    try std.testing.expectEqual(
        LIR.TailTransform.tce,
        lowered_source.lowered.lir_result.store.getProcSpecImmediate(target).tail_transform,
    );
    const target_calls = try collectAssignCallProcs(allocator, &lowered_source.lowered, target);
    defer allocator.free(target_calls);
    try std.testing.expectEqual(@as(usize, 0), target_calls.len);
}

test "mutually recursive direct wrappers are not inlined" {
    try expectRootTargetHasCalls(
        \\a : U64 -> U64
        \\a = |x| b(x)
        \\
        \\b : U64 -> U64
        \\b = |x| a(x)
        \\
        \\main : U64 -> U64
        \\main = |x| a(x)
    , .wrappers);
}

test "single-use capturing lambda is inlined with its captures bound" {
    // The lambda captures `offset`. Inlining binds the capture to the
    // caller's value, so the root calls `callee` itself, twice, and passes
    // no capture record anywhere. `callee` is called twice and is not a
    // wrapper, so it stays a procedure; the loop keeps `main` from being a
    // wrapper, which dev never inlines a source-single-use body into.
    const allocator = std.testing.allocator;
    for ([_]InlineSetting{
        .{ .mode = .wrappers, .clone_inlining = .all_calls },
        .{ .mode = .wrappers_and_source_single_use, .clone_inlining = .no_calls },
    }) |setting| {
        var lowered_source = try lowerModuleWithOptions(allocator,
            \\callee : U64 -> U64
            \\callee = |x| {
            \\    y = x * 3
            \\    if y > 10 y else x
            \\}
            \\
            \\main : U64 -> U64
            \\main = |offset| {
            \\    var $total = 0
            \\    var $i = 0
            \\    while $i < offset {
            \\        $total = $total + $i
            \\        $i = $i + 1
            \\    }
            \\    wrapper = |x| callee(x + offset)
            \\    wrapper($total) + callee(offset)
            \\}
        , setting.mode, .{ .spec_constr_clone_inlining = setting.clone_inlining });
        defer lowered_source.deinit(allocator);

        const root_calls = try collectAssignCallProcs(allocator, &lowered_source.lowered, try rootProc(&lowered_source.lowered));
        defer allocator.free(root_calls);

        try std.testing.expectEqual(@as(usize, 2), root_calls.len);
        for (root_calls) |call| {
            const target_shape = try collectProcShape(allocator, &lowered_source.lowered, call);
            try std.testing.expectEqual(@as(usize, 1), target_shape.arg_count);
        }
    }
}

test "issue 12029: recursion through an inlined capturing lambda is a loop" {
    // The lambda captures `n` and is called once where it is written, so it
    // is inlined and `capturing_lambda` calls itself in tail position. The
    // guard makes `capturing_lambda` a wrapper as well, and the two form a
    // cycle; rejecting only the wrapper leaves the lambda inlined.
    const allocator = std.testing.allocator;
    for ([_]InlineSetting{
        .{ .mode = .wrappers, .clone_inlining = .all_calls },
        .{ .mode = .wrappers_and_source_single_use, .clone_inlining = .no_calls },
    }) |setting| {
        var lowered_source = try lowerModuleWithOptions(allocator,
            \\capturing_lambda : U64 -> U64
            \\capturing_lambda = |n| if n == 0 0 else 0 |> (|_| capturing_lambda(n - 1))
            \\
            \\main : U64
            \\main = capturing_lambda(10)
        , setting.mode, .{ .spec_constr_clone_inlining = setting.clone_inlining });
        defer lowered_source.deinit(allocator);

        const target = try rootDirectCallTarget(allocator, &lowered_source.lowered);
        try std.testing.expectEqual(
            LIR.TailTransform.tce,
            lowered_source.lowered.lir_result.store.getProcSpecImmediate(target).tail_transform,
        );
        const target_calls = try collectAssignCallProcs(allocator, &lowered_source.lowered, target);
        defer allocator.free(target_calls);
        try std.testing.expectEqual(@as(usize, 0), target_calls.len);
    }
}
// ─── TRMC pass outcomes through the full pipeline ───

fn expectRootTargetTailTransform(
    source: []const u8,
    expected: LIR.TailTransform,
) TestError!void {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator, source, .none);
    defer lowered_source.deinit(allocator);

    const target = try rootDirectCallTarget(allocator, &lowered_source.lowered);
    try std.testing.expectEqual(
        expected,
        lowered_source.lowered.lir_result.store.getProcSpecImmediate(target).tail_transform,
    );
}

test "trmc: recursive list builder is TRMC-transformed through the pipeline" {
    try expectRootTargetTailTransform(
        \\LinkedList := [Nil, Cons(I64, LinkedList)]
        \\
        \\repeat : I64, I64 -> LinkedList
        \\repeat = |value, n| if n <= 0.I64 LinkedList.Nil else LinkedList.Cons(value, repeat(value, n - 1))
        \\
        \\main = repeat(7.I64, 3.I64)
    , .trmc);
}

test "trmc: accumulator recursion is TCE-transformed through the pipeline" {
    try expectRootTargetTailTransform(
        \\sum_to : I64, I64 -> I64
        \\sum_to = |n, acc| if n == 0.I64 acc else sum_to(n - 1, acc + n)
        \\
        \\main = sum_to(10.I64, 0.I64)
    , .tce);
}

test "trmc: result used before the constructor is not transformed" {
    try expectRootTargetTailTransform(
        \\LinkedList := [Nil, Cons(I64, LinkedList)]
        \\
        \\length_acc : LinkedList, I64 -> I64
        \\length_acc = |list, acc| match list {
        \\    Nil => acc
        \\    Cons(_, rest) => length_acc(rest, acc + 1)
        \\}
        \\
        \\with_lengths : I64 -> LinkedList
        \\with_lengths = |n| if n <= 0.I64 LinkedList.Nil else {
        \\    rest = with_lengths(n - 1)
        \\    LinkedList.Cons(length_acc(rest, 0), rest)
        \\}
        \\
        \\main = with_lengths(4.I64)
    , .none);
}

test "known-length List.iter collect specializes without unbound locals" {
    // Regression: collecting an Ok-length iterator (List.iter) under
    // optimization specializes a recursive capturing worker (List.iter's `make`
    // step). The specializer must reuse the source capture local ids; otherwise
    // a leftover direct call to the un-specialized worker references an unbound
    // capture local, which the ARC borrow certifier rejects. (Also exercises the
    // ARC use-after-realloc fix, since main's rewrite emits an owned variant.)
    const allocator = std.testing.allocator;
    var optimized = try lowerModule(allocator,
        \\main : List(I64)
        \\main =
        \\    Iter.collect(
        \\        Iter.map(List.iter([1.I64, 2, 3]), |i| i * 12),
        \\    )
    , .wrappers);
    defer optimized.deinit(allocator);
}

test "spec constr does not duplicate opaque let-bound direct calls" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64 }
        \\
        \\tick : I64 -> I64
        \\tick = |n| n + 1
        \\
        \\read_twice : State -> I64
        \\read_twice = |state| {
        \\    x = tick(state.n)
        \\    x + x
        \\}
        \\
        \\main : I64
        \\main = read_twice({ n: 1 })
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "direct_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "low_level_count", 2);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "struct_assign_count", 0);
}

test "spec constr does not duplicate opaque known-match payloads" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64 }
        \\Step : [One(I64)]
        \\
        \\tick : I64 -> I64
        \\tick = |n| n + 1
        \\
        \\read_twice : State -> I64
        \\read_twice = |state|
        \\    match One(tick(state.n)) {
        \\        One(x) => x + x
        \\    }
        \\
        \\main : I64
        \\main = read_twice({ n: 1 })
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "direct_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "low_level_count", 2);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "struct_assign_count", 0);
}

test "spec constr retains an exact virtual source frame for an inlined procedure" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModuleWithOptions(allocator,
        \\State : { n : U64 }
        \\
        \\read : State -> U64
        \\read = |state| state.n
        \\
        \\main : U64
        \\main = Iter.fold([{ n: 1.U64 }, { n: 2 }].iter().map(read), 0, |acc, n| acc + n)
    , .wrappers, .{});
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    try std.testing.expect(store.inline_scopes.len() > 0);

    var found_source_scope = false;
    for (0..store.cf_stmts.len()) |stmt_index| {
        const stmt_id: LIR.CFStmtId = @fromBackingInt(@intCast(@as(u32, @intCast(stmt_index))));
        const scope_id = store.stmtInlineScope(stmt_id);
        if (scope_id == LIR.InlineScopeId.none) continue;
        const scope = store.inlineScope(scope_id);
        if (scope.source_name.isNone()) continue;
        if (!std.mem.eql(u8, store.getString(scope.source_name), "read")) continue;
        if (!scope.call_site.hasLocation()) continue;

        found_source_scope = true;
        try std.testing.expect(scope.source_loc.hasLocation());
        try std.testing.expect(store.stmtLoc(stmt_id).hasLocation());
    }
    try std.testing.expect(found_source_scope);
}

test "interpreter captures the virtual source frame of an inlined crash" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModuleWithOptions(allocator,
        \\State : { n : U64 }
        \\
        \\read : State -> U64
        \\read = |_state| {
        \\    crash "inline boom"
        \\}
        \\
        \\main : U64
        \\main = Iter.fold([{ n: 1.U64 }].iter().map(read), 0, |acc, n| acc + n)
    , .wrappers, .{});
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        store,
        &lowered_source.lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();

    _ = interpreter.eval(.{ .proc_id = try rootProc(&lowered_source.lowered) }) catch |err| {
        try std.testing.expectEqual(error.Crash, err);
        const scope_id = interpreter.getFailedInlineScope() orelse return error.TestUnexpectedResult;
        const scope = store.inlineScope(scope_id);
        try std.testing.expect(!scope.source_name.isNone());
        try std.testing.expectEqualStrings("read", store.getString(scope.source_name));
        try std.testing.expect(scope.source_loc.hasLocation());
        try std.testing.expect(scope.call_site.hasLocation());
        return;
    };
    return error.TestUnexpectedResult;
}

test "boxy lowering preserves a runtime-built crash message" {
    const allocator = std.testing.allocator;
    const expected_message = "runtime-built crash message long enough for heap storage: 42";
    var lowered_source = try lowerModuleWithOptions(allocator,
        \\main : I64
        \\main = {
        \\    n : I64
        \\    n = 42
        \\    crash "runtime-built crash message long enough for heap storage: ${n.to_str()}"
        \\}
    , .none, .{ .specialization_strategy = .boxy });
    defer lowered_source.deinit(allocator);

    const result = &lowered_source.lowered.lir_result;
    var found_local_crash_message = false;
    for (0..result.store.cf_stmts.len()) |stmt_index| {
        const stmt_id: LIR.CFStmtId = @fromBackingInt(@intCast(@as(u32, @intCast(stmt_index))));
        const stmt = result.store.getCFStmt(stmt_id);
        if (std.meta.activeTag(stmt) != .crash) continue;
        switch (stmt.crash.msg) {
            .literal => {},
            .local => found_local_crash_message = true,
        }
    }
    try std.testing.expect(found_local_crash_message);

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &result.store,
        &result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();

    _ = interpreter.eval(.{ .proc_id = try rootProc(&lowered_source.lowered) }) catch |err| {
        try std.testing.expectEqual(error.Crash, err);
        try std.testing.expectEqualStrings(expected_message, interpreter.getCrashMessage());
        return;
    };
    return error.TestUnexpectedResult;
}

test "issue 11024 boxy materializes imported defaults for repeated empty constructions" {
    const allocator = std.testing.allocator;
    const cfg_module =
        \\Cfg := { f : U8 -> U8 ?? |n| n + 5, amount : U8 ?? 7, extra ?: U8 }
    ;
    const source =
        \\import Cfg
        \\make : {} -> Cfg.Cfg
        \\make = |_| {}
        \\main = {
        \\    first = make({})
        \\    second = make({})
        \\    f = first.f
        \\    g = second.f
        \\    f(1) + g(2) + first.amount + second.amount + (first.?extra ?? 9)
        \\}
    ;
    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Cfg", .source = cfg_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("36", output);
}

test "issue 11099 boxy dispatches an imported procedure stored in a record" {
    const allocator = std.testing.allocator;
    const tp_module =
        \\Tp := [].{
        \\    effects = { send: send }
        \\
        \\    send = |x| x.concat("!")
        \\}
    ;
    const source =
        \\import Tp
        \\
        \\main = {
        \\    send = Tp.effects.send
        \\    send("hi")
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Tp", .source = tp_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("\"hi!\"", output);
}

// repro for https://github.com/roc-lang/roc/issues/12609
// An unannotated inline lambda that dispatches a method on its parameter,
// stored in a record in another module, must run when read out and called.
test "issue 12609 boxy dispatches an imported inline lambda stored in a record" {
    const allocator = std.testing.allocator;
    const hooks_module =
        \\Hooks :: [].{
        \\    hooks = {
        \\        shout: |s| s.concat("!"),
        \\    }
        \\}
    ;
    const source =
        \\import Hooks
        \\
        \\main = {
        \\    shout = Hooks.hooks.shout
        \\    shout("hi")
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Hooks", .source = hooks_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("\"hi!\"", output);
}

test "issue 12609 lss dispatches an imported inline lambda stored in a record" {
    const allocator = std.testing.allocator;
    const hooks_module =
        \\Hooks :: [].{
        \\    hooks = {
        \\        shout: |s| s.concat("!"),
        \\    }
        \\}
    ;
    const source =
        \\import Hooks
        \\
        \\main = {
        \\    shout = Hooks.hooks.shout
        \\    shout("hi")
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Hooks", .source = hooks_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("\"hi!\"", output);
}

test "issue 12609 boxy runs imported stored inline lambdas at two types" {
    const allocator = std.testing.allocator;
    const hooks_module =
        \\Hooks :: [].{
        \\    pair = (|s| s.concat("!"), 1)
        \\    fns = [|s| s.concat(s)]
        \\}
    ;
    const source =
        \\import Hooks
        \\
        \\main = {
        \\    (shout, _) = Hooks.pair
        \\    text = match Hooks.fns {
        \\        [twice] => twice("ab")
        \\        _ => ""
        \\    }
        \\    bytes = match Hooks.fns {
        \\        [twice] => twice([1.U8, 2])
        \\        _ => []
        \\    }
        \\    (shout("hi"), text, bytes)
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Hooks", .source = hooks_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("(\"hi!\", \"abab\", [1, 2, 1, 2])", output);
}

test "issue 12609 lss runs imported stored inline lambdas at two types" {
    const allocator = std.testing.allocator;
    const hooks_module =
        \\Hooks :: [].{
        \\    pair = (|s| s.concat("!"), 1)
        \\    fns = [|s| s.concat(s)]
        \\}
    ;
    const source =
        \\import Hooks
        \\
        \\main = {
        \\    (shout, _) = Hooks.pair
        \\    text = match Hooks.fns {
        \\        [twice] => twice("ab")
        \\        _ => ""
        \\    }
        \\    bytes = match Hooks.fns {
        \\        [twice] => twice([1.U8, 2])
        \\        _ => []
        \\    }
        \\    (shout("hi"), text, bytes)
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Hooks", .source = hooks_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("(\"hi!\", \"abab\", [1, 2, 1, 2])", output);
}

// repro for https://github.com/roc-lang/roc/issues/12984
//
// The `_` in the annotation leaves the error row and the quote literal's type
// to the body, so the body's scheme quantifies them and `count_down` takes the
// literal's converted value as a hidden argument. The recursive call shares
// those variables with the body and forwards that argument.
test "issue 12984 boxy forwards a hole-inferred literal argument through an annotated recursive call" {
    const allocator = std.testing.allocator;
    const source =
        \\count_down : U64 -> Try(U64, _)
        \\count_down = |n| if n == 7 Err(Seven("seven")) else if n == 0 Ok(n) else count_down(n - 1)
        \\
        \\main = (count_down(3), count_down(9))
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("(Ok(0), Err(Seven(\"seven\")))", output);
}

test "issue 12984 boxy forwards hole-inferred literal arguments across a mutually recursive group" {
    const allocator = std.testing.allocator;
    const source =
        \\count_down : U64 -> Try(U64, _)
        \\count_down = |n| if n == 7 Err(Seven("seven")) else if n == 0 Ok(n) else step(n - 1)
        \\
        \\step : U64 -> Try(U64, _)
        \\step = |n| if n == 3 Err(Three("three")) else count_down(n)
        \\
        \\main = (count_down(2), count_down(5), count_down(9))
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("(Ok(0), Err(Three(\"three\")), Err(Seven(\"seven\")))", output);
}

test "issue 12609 boxy runs imported lambdas a stored conditional, match, or block selects" {
    const allocator = std.testing.allocator;
    const hooks_module =
        \\Hooks :: [].{
        \\    flag = Bool.True
        \\    hooks = {
        \\        dup: if flag |s| s.concat(s) else |s| s,
        \\        shout: match 1 {
        \\            1 => |s| s.concat("!")
        \\            _ => |s| s
        \\        },
        \\        suffix: {
        \\            tail = "?"
        \\            |s| s.concat(tail)
        \\        },
        \\    }
        \\}
    ;
    const source =
        \\import Hooks
        \\
        \\main = ((Hooks.hooks.dup)("ab"), (Hooks.hooks.dup)([1.U8]), (Hooks.hooks.shout)("hi"), (Hooks.hooks.suffix)("ok"))
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Hooks", .source = hooks_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("(\"abab\", [1, 1], \"hi!\", \"ok?\")", output);
}

test "issue 12609 lss runs imported lambdas a stored conditional, match, or block selects" {
    const allocator = std.testing.allocator;
    const hooks_module =
        \\Hooks :: [].{
        \\    flag = Bool.True
        \\    hooks = {
        \\        dup: if flag |s| s.concat(s) else |s| s,
        \\        shout: match 1 {
        \\            1 => |s| s.concat("!")
        \\            _ => |s| s
        \\        },
        \\        suffix: {
        \\            tail = "?"
        \\            |s| s.concat(tail)
        \\        },
        \\    }
        \\}
    ;
    const source =
        \\import Hooks
        \\
        \\main = ((Hooks.hooks.dup)("ab"), (Hooks.hooks.dup)([1.U8]), (Hooks.hooks.shout)("hi"), (Hooks.hooks.suffix)("ok"))
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Hooks", .source = hooks_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("(\"abab\", [1, 1], \"hi!\", \"ok?\")", output);
}

test "generated inspect renderings append onto one reserved accumulator" {
    // A record, a tuple, a tag with payloads, and a nested list, each rendered
    // by generated code: every piece is joined with `str_append`, each
    // rendering of several pieces reserves its literal text first, and no
    // `str_concat` is generated.
    const allocator = std.testing.allocator;
    var optimized = try lowerModule(allocator,
        \\Shape : [Circle(F64), Rect(F64, F64), Dot]
        \\
        \\main : { name : Str, count : U64, shape : Shape, pair : (I64, Str), rows : List(List(U8)) } -> Str
        \\main = |value| Str.inspect(value)
    , .wrappers);
    defer optimized.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "str_concat_count"));
    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "str_append_count") > 0);
    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "str_reserve_count") > 0);
}

test "a spelled Str.concat keeps str_concat beside a generated rendering" {
    const allocator = std.testing.allocator;
    var optimized = try lowerModule(allocator,
        \\main : { left : Str, right : U64 } -> Str
        \\main = |value| Str.concat(value.left, Str.inspect(value))
    , .wrappers);
    defer optimized.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 1), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "str_concat_count"));
    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "str_append_count") > 0);
}

test "issue 11170 boxy generic inspect preserves SIMD descriptor methods" {
    const allocator = std.testing.allocator;
    const source =
        \\render : a -> Str
        \\render = |value| Str.inspect(value)
        \\main = render({ boxed: Box.box(U64x2.default().with_lane(1, 9)), vectors: [I64x2.splat(-1)] })
    ;
    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);

    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("\"{ boxed: Box(U64x2(0, 9)), vectors: [I64x2(-1, -1)] }\"", output);
}

test "spec constr preserves direct call argument effect order" {
    try expectOptimizedDbgEvents(
        \\State : { n : I64 }
        \\
        \\tap : I64 -> I64
        \\tap = |n| {
        \\    dbg "arg"
        \\    n
        \\}
        \\
        \\use_after : State, I64 -> I64
        \\use_after = |state, x| {
        \\    dbg "callee-before"
        \\    state.n + x
        \\}
        \\
        \\outer : State -> I64
        \\outer = |state|
        \\    use_after({ n: state.n }, tap(state.n))
        \\
        \\main : I64
        \\main = outer({ n: 1 })
    , &.{ "\"arg\"", "\"callee-before\"" });
}

test "spec constr preserves left-to-right order for multiple unsafe call args" {
    try expectOptimizedDbgEvents(
        \\State : { n : I64 }
        \\
        \\tap_one : I64 -> I64
        \\tap_one = |n| {
        \\    dbg "arg-one"
        \\    n
        \\}
        \\
        \\tap_two : I64 -> I64
        \\tap_two = |n| {
        \\    dbg "arg-two"
        \\    n + 1
        \\}
        \\
        \\combine_after : State, I64, I64 -> I64
        \\combine_after = |state, x, y| {
        \\    dbg "callee-before"
        \\    state.n + x + y
        \\}
        \\
        \\outer : State -> I64
        \\outer = |state|
        \\    combine_after({ n: state.n }, tap_one(state.n), tap_two(state.n))
        \\
        \\main : I64
        \\main = outer({ n: 1 })
    , &.{ "\"arg-one\"", "\"arg-two\"", "\"callee-before\"" });
}

test "spec constr preserves substituted capture order before direct call args" {
    try expectOptimizedDbgEvents(
        \\State : { n : I64 }
        \\
        \\tap_capture : I64 -> I64
        \\tap_capture = |n| {
        \\    dbg "capture"
        \\    n
        \\}
        \\
        \\tap_arg : I64 -> I64
        \\tap_arg = |n| {
        \\    dbg "arg"
        \\    n
        \\}
        \\
        \\outer : State, I64 -> I64
        \\outer = |state, seed| {
        \\    inner = |next, arg| {
        \\        dbg "callee-before"
        \\        seed + next.n + arg
        \\    }
        \\    inner({ n: seed }, tap_arg(state.n))
        \\}
        \\
        \\main : I64
        \\main = outer({ n: 1 }, tap_capture(2))
    , &.{ "\"capture\"", "\"arg\"", "\"callee-before\"" });
}

test "spec constr preserves callable argument effect order" {
    try expectOptimizedDbgEvents(
        \\State : { n : I64 }
        \\
        \\tap : I64 -> I64
        \\tap = |n| {
        \\    dbg "arg"
        \\    n
        \\}
        \\
        \\call_it : State, (I64 -> I64) -> I64
        \\call_it = |state, f|
        \\    f(tap(state.n))
        \\
        \\outer : State -> I64
        \\outer = |state| {
        \\    f = |x| {
        \\        dbg "fn-before"
        \\        x
        \\    }
        \\    call_it({ n: state.n }, f)
        \\}
        \\
        \\main : I64
        \\main = outer({ n: 1 })
    , &.{ "\"arg\"", "\"fn-before\"" });
}

test "spec constr preserves known-match single-use payload effect order" {
    try expectOptimizedDbgEvents(
        \\State : { n : I64 }
        \\Step : [One(I64)]
        \\
        \\tap : I64 -> I64
        \\tap = |n| {
        \\    dbg "payload"
        \\    n
        \\}
        \\
        \\outer : State -> I64
        \\outer = |state|
        \\    match One(tap(state.n)) {
        \\        One(x) => {
        \\            dbg "branch-before"
        \\            x
        \\        }
        \\    }
        \\
        \\main : I64
        \\main = outer({ n: 1 })
    , &.{ "\"payload\"", "\"branch-before\"" });
}

test "spec constr preserves nested known-match payload effect order" {
    try expectOptimizedDbgEvents(
        \\State : { n : I64 }
        \\Step : [One({ item : I64 })]
        \\
        \\tap : I64 -> I64
        \\tap = |n| {
        \\    dbg "payload"
        \\    n
        \\}
        \\
        \\consume : State, Step -> I64
        \\consume = |state, step|
        \\    match step {
        \\        One({ item }) => {
        \\            dbg "branch-before"
        \\            state.n + item
        \\        }
        \\    }
        \\
        \\outer : State -> I64
        \\outer = |state|
        \\    consume({ n: state.n }, One({ item: tap(state.n) }))
        \\
        \\main : I64
        \\main = outer({ n: 1 })
    , &.{ "\"payload\"", "\"branch-before\"" });
}

test "spec constr runs the parts of a let's only arm value once, before the rest of the block" {
    try expectOptimizedDbgEvents(
        \\tap : I64 -> I64
        \\tap = |n| {
        \\    dbg "part"
        \\    if n < 0 { tap(n + 1) } else { n }
        \\}
        \\
        \\pick : Bool, I64 -> I64
        \\pick = |flag, n| {
        \\    a : (I64, I64)
        \\    a = if flag { crash "flag" } else { (tap(n), 1) }
        \\    dbg "rest"
        \\    b = List.map([1.I64, 2], |k| if k == 1 { a } else { (k, k) })
        \\    a.0 + a.1 + List.fold(b, 0, |sum, pair| sum + pair.0)
        \\}
        \\
        \\main : I64
        \\main = pick(Str.is_empty("k"), 1) + pick(Str.is_empty("l"), 2)
    , &.{ "\"part\"", "\"rest\"", "\"part\"", "\"rest\"" });
}

test "spec constr writes dynamically discovered workers once" {
    const allocator = std.testing.allocator;
    const source =
        \\Step : [Start(I64), Loop(I64)]
        \\
        \\go : Step -> I64
        \\go = |step|
        \\    match step {
        \\        Start(n) => {
        \\            next = Loop(n)
        \\            go(next)
        \\        }
        \\        Loop(n) => tick(n)
        \\    }
        \\
        \\tick : I64 -> I64
        \\tick = |n| n + 1
        \\
        \\main : I64
        \\main = go(Start(1))
    ;

    var lifted = try liftModuleAfterSpecConstr(allocator, source);
    defer lifted.deinit(allocator);

    for (lifted.lifted.fnsView()) |fn_| {
        try std.testing.expect(fn_.body == .roc);
    }
}

test "spec constr specializes recursive record state" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64, acc : I64 }
        \\
        \\sum_record : State -> I64
        \\sum_record = |state|
        \\    if state.n == 0 {
        \\        state.acc
        \\    } else {
        \\        sum_record({ n: state.n - 1, acc: state.acc + state.n })
        \\    }
        \\
        \\main : I64
        \\main = sum_record({ n: 4, acc: 0 })
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    // Adapted from the GHC code base's SpecConstr examples for inspected loop state.
    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, directRecordWorkerIsSpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, directRecordWorkerIsGeneric));

    // Without call specialization the proc keeps its aggregate argument, but
    // join scalarization still dissolves the loop-carried record.
    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, directRecordWorkerIsSpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, directRecordWorkerIsGeneric));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, unspecializedWorkerLoopIsScalarized));
}

test "spec constr specializes record state carried by while loop" {
    const allocator = std.testing.allocator;
    const source =
        \\Start : { n : I64 }
        \\State : { n : I64, acc : I64 }
        \\
        \\sum_from : Start -> I64
        \\sum_from = |start| {
        \\    var $state = { n: start.n, acc: 0 }
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, acc: $state.acc + $state.n }
        \\    }
        \\
        \\    $state.acc
        \\}
        \\
        \\main : I64
        \\main = sum_from({ n: 4 })
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    // Sealed source-body cloning can inline the specialized worker completely;
    // pin the scalarized loop in the root rather than an incidental proc split.
    const optimized_root_shape = try collectProcShape(allocator, &optimized.lowered, try rootProc(&optimized.lowered));
    try std.testing.expectEqual(@as(usize, 0), optimized_root_shape.arg_count);
    try std.testing.expectEqual(@as(usize, 0), optimized_root_shape.direct_call_count);
    try std.testing.expect(optimized_root_shape.join_count >= 1);
    try std.testing.expectEqual(@as(usize, 2), optimized_root_shape.max_join_param_count);
    try std.testing.expect(optimized_root_shape.jump_count >= 2);
    try std.testing.expectEqual(@as(usize, 0), optimized_root_shape.struct_assign_count);
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, whileRecordStateWorkerIsGeneric));

    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateWorkerIsGeneric));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateWorkerIsScalarizedUnspecialized));
}

test "spec constr specializes recursive tuple state" {
    const allocator = std.testing.allocator;
    const source =
        \\sum_tuple : (I64, I64) -> I64
        \\sum_tuple = |state|
        \\    match state {
        \\        (n, acc) =>
        \\            if n == 0 {
        \\                acc
        \\            } else {
        \\                sum_tuple((n - 1, acc + n))
        \\            }
        \\    }
        \\
        \\main : I64
        \\main = sum_tuple((4, 0))
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    // Adapted from the GHC code base's SpecConstr strict-tuple examples.
    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, directTupleWorkerIsSpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, directTupleWorkerIsGeneric));

    // As with record state: no call specialization, but the loop-carried
    // tuple still scalarizes.
    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, directTupleWorkerIsSpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, directTupleWorkerIsGeneric));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, unspecializedWorkerLoopIsScalarized));
}

test "spec constr leaves uninspected constructor arguments generic" {
    const allocator = std.testing.allocator;
    const source =
        \\unused_state : { n : I64 }, I64 -> I64
        \\unused_state = |state, n|
        \\    if n == 0 {
        \\        0
        \\    } else {
        \\        unused_state({ n: n }, n - 1)
        \\    }
        \\
        \\main : I64
        \\main = unused_state({ n: 0 }, 3)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    // Adapted from the GHC code base's Note [Good arguments].
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, unusedStateWorkerIsSpecialized));
    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, unusedStateWorkerIsGeneric));

    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, unusedStateWorkerIsSpecialized));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, unusedStateWorkerIsGeneric));
}

test "spec constr specializes tagged recursive state" {
    const allocator = std.testing.allocator;
    const source =
        \\Step : [Done, More(I64)]
        \\
        \\count_down : Step, I64 -> I64
        \\count_down = |step, acc|
        \\    match step {
        \\        Done => acc
        \\        More(n) =>
        \\            if n == 0 {
        \\                count_down(Done, acc)
        \\            } else {
        \\                count_down(More(n - 1), acc + n)
        \\            }
        \\    }
        \\
        \\main : I64
        \\main = count_down(More(4), 0)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    // Adapted from the GHC code base's SpecConstr constructor-call examples.
    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, taggedStepWorkerIsSpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, taggedStepWorkerIsGeneric));

    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, taggedStepWorkerIsSpecialized));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, taggedStepWorkerIsGeneric));
}

test "spec constr uses fully known entry shape for multiple tuple states" {
    const allocator = std.testing.allocator;
    const source =
        \\roman : I64, (I64, I64), (I64, I64) -> I64
        \\roman = |n, p, q|
        \\    if n == 0 {
        \\        p.0 + q.0
        \\    } else if n > 2 {
        \\        roman(n - 1, (p.1, p.0), q)
        \\    } else {
        \\        roman(n - 1, p, (q.1, q.0))
        \\    }
        \\
        \\main : I64
        \\main = roman(4, (1, 2), (3, 4))
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    // Adapted from the GHC code base's testsuite/tests/eyeball/spec-constr1.hs.
    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, multiTupleWorkerIsFullySpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, multiTupleWorkerIsGeneric));

    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, multiTupleWorkerIsFullySpecialized));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, multiTupleWorkerIsGeneric));
}

test "LIR statements and procs carry resolved source locations" {
    const allocator = std.testing.allocator;

    const source =
        \\add2 : U64 -> U64
        \\add2 = |n| n + 2
        \\
        \\mul3 : U64 -> U64
        \\mul3 = |n| n * 3
        \\
        \\main : U64
        \\main = {
        \\    x = 40
        \\    mul3(add2(x))
        \\}
    ;

    var lowered_source = try lowerModuleWithProcDebugNames(allocator, source, .none);
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    try std.testing.expectEqual(store.getCFStmts().len, store.cf_stmt_sources.unsafeRawItemsForView().len);
    try std.testing.expectEqual(store.getProcSpecs().len, store.proc_locs.unsafeRawItemsForView().len);
    try std.testing.expectEqual(store.getProcSpecs().len, store.proc_debug_names.unsafeRawItemsForView().len);
    var named: usize = 0;
    for (store.proc_debug_names.unsafeRawItemsForView()) |name| {
        if (name != base.StringLiteral.Idx.none) named += 1;
    }
    try std.testing.expect(named > 0);
    try std.testing.expect(store.sourceFileCount() >= 1);

    var located: usize = 0;
    for (store.getCFStmts(), 0..) |stmt, stmt_index| {
        const stmt_id: lir.LIR.CFStmtId = @fromBackingInt(@intCast(stmt_index));
        const loc = store.stmtLoc(stmt_id);
        const region = store.stmtRegion(stmt_id);
        const has_source = switch (stmt) {
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            => false,

            .init_uninitialized,
            .assign_ref,
            .dyn,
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
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => true,
        };
        if (!has_source) {
            try std.testing.expect(!loc.hasLocation());
            try std.testing.expect(region.isEmpty());
        }
        if (loc.hasLocation()) {
            located += 1;
            try std.testing.expect(!region.isEmpty());
            try std.testing.expect(loc.fileIndex() < store.sourceFileCount());
            try std.testing.expect(loc.line >= 1);
            try std.testing.expect(loc.column >= 1);
        }
    }
    try std.testing.expect(located > 0);

    var located_procs: usize = 0;
    for (store.proc_locs.unsafeRawItemsForView()) |loc| {
        if (loc.hasLocation()) {
            located_procs += 1;
            try std.testing.expect(loc.fileIndex() < store.sourceFileCount());
        }
    }
    try std.testing.expect(located_procs > 0);

    var found_add2 = false;
    var found_mul3 = false;
    for (0..store.getProcSpecs().len) |i| {
        const name = store.procDebugName(@fromBackingInt(@intCast(i))) orelse continue;
        if (std.mem.eql(u8, name, "add2")) found_add2 = true;
        if (std.mem.eql(u8, name, "mul3")) found_mul3 = true;
    }
    try std.testing.expect(found_add2);
    try std.testing.expect(found_mul3);
}

fn countProcsNamed(store: *const lir.LirStore, name: []const u8) usize {
    var count: usize = 0;
    for (0..store.getProcSpecs().len) |i| {
        const proc_name = store.procDebugName(@fromBackingInt(@intCast(i))) orelse continue;
        if (std.mem.eql(u8, proc_name, name)) count += 1;
    }
    return count;
}

test "demand-shaped builtin specializations share one procedure per demand shape" {
    const allocator = std.testing.allocator;

    // `List.len` and `List.is_empty` demand nothing of their item type
    // (design.md "Specialization By Demand"): `list_len` reads the list
    // header, and `List.is_empty`'s body only passes its list to `List.len`.
    // Every direct call's request is shaped to `List(hole)`, so the three
    // item types `{ a : U64 }`, `{ b : U64 }`, and `Str` share one
    // specialization of each.
    const source =
        \\count_all : List({ a : U64 }), List({ b : U64 }), List(Str) -> U64
        \\count_all = |xs, ys, strs| List.len(xs) + List.len(ys) + List.len(strs)
        \\
        \\no_items : List({ a : U64 }), List({ b : U64 }) -> Bool
        \\no_items = |xs, ys| List.is_empty(xs) and List.is_empty(ys)
        \\
        \\main : U64
        \\main = {
        \\    xs = [{ a: 1 }, { a: 2 }]
        \\    ys = [{ b: 3 }]
        \\    if no_items(xs, ys) 0 else count_all(xs, ys, ["x", "y"])
        \\}
    ;

    var lowered_source = try lowerModuleWithProcDebugNames(allocator, source, .none);
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    try std.testing.expectEqual(@as(usize, 1), countProcsNamed(store, "Builtin.List.len"));
    try std.testing.expectEqual(@as(usize, 1), countProcsNamed(store, "Builtin.List.is_empty"));
}

test "referenced but uncalled function does not materialize a proc" {
    const allocator = std.testing.allocator;

    const source =
        \\unused : U64 -> U64
        \\unused = |n| n + 1
        \\
        \\main : U64
        \\main = {
        \\    _fn = unused
        \\    0
        \\}
    ;

    var lowered_source = try lowerModuleWithProcDebugNames(allocator, source, .none);
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    var found_unused = false;
    for (0..store.getProcSpecs().len) |i| {
        const name = store.procDebugName(@fromBackingInt(@intCast(i))) orelse continue;
        if (std.mem.eql(u8, name, "unused")) found_unused = true;
    }
    try std.testing.expect(!found_unused);
}

test "LIR statements carry source locations under optimizing inline mode" {
    const allocator = std.testing.allocator;

    const source =
        \\add2 : U64 -> U64
        \\add2 = |n| n + 2
        \\
        \\main : U64
        \\main = {
        \\    x = 40
        \\    add2(x)
        \\}
    ;

    var lowered_source = try lowerModule(allocator, source, .wrappers);
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    var located: usize = 0;
    for (0..store.getCFStmts().len) |stmt_index| {
        const stmt_id: lir.LIR.CFStmtId = @fromBackingInt(@intCast(stmt_index));
        const loc = store.stmtLoc(stmt_id);
        const region = store.stmtRegion(stmt_id);
        if (loc.hasLocation()) located += 1;
        if (loc.hasLocation()) try std.testing.expect(!region.isEmpty());
    }
    try std.testing.expect(located > 0);
}

test "adjacent string interpolation patterns lower to grouped LIR match set" {
    const allocator = std.testing.allocator;

    const source =
        \\classify : Str -> Str
        \\classify = |s| match s {
        \\    "a${x}z" => x
        \\    "b${y}z" => y
        \\    "${_}.txt" => "file"
        \\    _ => "miss"
        \\}
        \\
        \\main : Str
        \\main = classify("bOKz")
    ;

    var lowered_source = try lowerModule(allocator, source, .none);
    defer lowered_source.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &lowered_source.lowered, hasGroupedStrMatchSet));
}

test "LIR locals carry source-level names" {
    const allocator = std.testing.allocator;

    const source =
        \\compute : U64 -> U64
        \\compute = |n| {
        \\    first_part = n * 2
        \\    second_part = first_part + 1
        \\    second_part
        \\}
        \\
        \\main : U64
        \\main = compute(20)
    ;

    var lowered_source = try lowerModule(allocator, source, .none);
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    try std.testing.expectEqual(store.getLocals().len, store.local_names.unsafeRawItemsForView().len);

    var found_first = false;
    var found_second = false;
    for (0..store.getLocals().len) |i| {
        const name = store.localName(@fromBackingInt(@intCast(i))) orelse continue;
        if (std.mem.eql(u8, name, "first_part")) found_first = true;
        if (std.mem.eql(u8, name, "second_part")) found_second = true;
    }
    try std.testing.expect(found_first);
    try std.testing.expect(found_second);
}

test "a capture slot of a lifted closure reads as a slot only of the closure's body" {
    const allocator = std.testing.allocator;
    // Each closure's capture slot is the enclosing function's parameter
    // local, which the enclosing body must keep reading as its own parameter.
    const source =
        \\get : U64 -> U64
        \\get = |x| {
        \\    var $out = 0.U64
        \\    if x > 3 {
        \\        $out = x * 2
        \\    }
        \\    $out = $out + (|| x)()
        \\    $out
        \\}
        \\pick : U64 -> U64
        \\pick = |x| match x {
        \\    0 => (|| x)()
        \\    _ => (|| x)()
        \\}
        \\main : U64 -> U64
        \\main = |n| get(n) + get(n + 1) + pick(n) + pick(n + 2)
    ;
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
        var lowered = try lowerModule(allocator, source, inline_mode);
        defer lowered.deinit(allocator);
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        {
            const result = &lowered.lowered.lir_result;
            var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
            defer static_strings.deinit();
            var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
            defer interpreter.deinit();
            var n: u64 = 5;
            const evaluated = try interpreter.eval(.{
                .proc_id = try rootProc(&lowered.lowered),
                .arg_layouts = &.{.u64},
                .arg_ptr = @ptrCast(&n),
            });
            try std.testing.expectEqual(@as(u64, 45), evaluated.value.read(u64));
        }
        try runtime_env.checkForLeaks();
    }
}

test "issue 12976 a function returning a parameter its closure also captures lowers at every inline mode" {
    // repro for https://github.com/roc-lang/roc/issues/12976
    // `pass`'s parameter is also capture 0 of the closure it builds. Deciding
    // whether inlining `pass(A)` is productive reads what `pass` builds at
    // `.0`, which is `pass`'s own argument, not a capture `pass(A)` supplies.
    const allocator = std.testing.allocator;
    const source =
        \\pass : [A, B] -> ([A, B], ({} -> [A, B]))
        \\pass = |x| (x, |_| x)
        \\pick : [A, B] -> U64
        \\pick = |t| match t {
        \\    A => 1
        \\    B => 2
        \\}
        \\main : U64 -> U64
        \\main = |n| {
        \\    r = pass(A)
        \\    pick(r.0) + n
        \\}
    ;
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .procedures, .wrappers }) |inline_mode| {
        var lowered = try lowerModule(allocator, source, inline_mode);
        defer lowered.deinit(allocator);
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        {
            const result = &lowered.lowered.lir_result;
            var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
            defer static_strings.deinit();
            var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
            defer interpreter.deinit();
            var n: u64 = 5;
            const evaluated = try interpreter.eval(.{
                .proc_id = try rootProc(&lowered.lowered),
                .arg_layouts = &.{.u64},
                .arg_ptr = @ptrCast(&n),
            });
            try std.testing.expectEqual(@as(u64, 6), evaluated.value.read(u64));
        }
        try runtime_env.checkForLeaks();
    }
}

test "a body inlined at two instances of its group in one procedure binds its locals afresh each time" {
    // `go` is called once with each of two closures, so it has one instance
    // per lambda set and each instance is a single-use body that `main`
    // inlines. Both inlined copies read the same lifted body, so `call` in
    // the second copy is a different value with a different callable layout
    // from `call` in the first.
    const allocator = std.testing.allocator;
    const source =
        \\Step := [Step((U64 -> Step))]
        \\Cols : { items : List(U64), other : List(U64) }
        \\nested : Cols -> Step
        \\nested = |cols0| {
        \\    held = { cols: cols0 }
        \\    Step.Step(|i| {
        \\        { items, other } = held.cols
        \\        nested({ items: items.set(i, i) ?? crash "items", other })
        \\    })
        \\}
        \\flat : Cols -> Step
        \\flat = |cols0| {
        \\    held = { items: cols0.items, other: cols0.other }
        \\    Step.Step(|i| {
        \\        { items, other } = held
        \\        flat({ items: items.set(i, i) ?? crash "items", other })
        \\    })
        \\}
        \\go : Step -> U64
        \\go = |start| {
        \\    Step.Step(call) = [start].get(0) ?? crash "kid"
        \\    _ = call(1)
        \\    1
        \\}
        \\main : U64 -> U64
        \\main = |n| {
        \\    cols = { items: List.repeat(0, n), other: List.repeat(0, n) }
        \\    go(nested(cols)) + go(flat(cols)) + n
        \\}
    ;
    var lowered = try lowerModule(allocator, source, .wrappers);
    defer lowered.deinit(allocator);
    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    {
        const result = &lowered.lowered.lir_result;
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
        defer interpreter.deinit();
        var n: u64 = 5;
        const evaluated = try interpreter.eval(.{
            .proc_id = try rootProc(&lowered.lowered),
            .arg_layouts = &.{.u64},
            .arg_ptr = @ptrCast(&n),
        });
        try std.testing.expectEqual(@as(u64, 7), evaluated.value.read(u64));
    }
    try runtime_env.checkForLeaks();
}

test "issue 13208 a record update keeps an iterator field passed through an annotated public Iter" {
    // repro for https://github.com/roc-lang/roc/issues/13208
    // `count` declares a public `Iter(U64)` parameter, and its caller passes
    // `List.iter`'s iterator. `{ ..cursor, n: ... }` leaves the `items` field
    // unchanged, so the update's result keeps the base's `items` type, and
    // every inline mode lowers and runs the program to 1 + 2 + 3.
    const allocator = std.testing.allocator;
    const source =
        \\count : Iter(U64) -> Iter(U64)
        \\count = |items| Iter.custom(
        \\    { items, n: 0 },
        \\    Err(Unknown),
        \\    |cursor| match cursor.items.next() {
        \\        Done => Err(NoMore)
        \\        Skip({ rest }) => Ok((0, { ..cursor, items: rest }))
        \\        One({ rest, .. }) => {
        \\            next = { ..cursor, n: cursor.n + 1 }
        \\            Ok((next.n, { ..next, items: rest }))
        \\        }
        \\    },
        \\)
        \\
        \\main : U64
        \\main = {
        \\    var $sum = 0
        \\    for n in count(List.iter([10, 20, 30])) {
        \\        $sum = $sum + n
        \\    }
        \\    $sum
        \\}
    ;
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .procedures, .wrappers }) |inline_mode| {
        var lowered = try lowerModule(allocator, source, inline_mode);
        defer lowered.deinit(allocator);
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        {
            const result = &lowered.lowered.lir_result;
            var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
            defer static_strings.deinit();
            var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
            defer interpreter.deinit();
            const evaluated = try interpreter.eval(.{ .proc_id = try rootProc(&lowered.lowered) });
            try std.testing.expectEqual(@as(u64, 6), evaluated.value.read(u64));
        }
        try runtime_env.checkForLeaks();
    }
}

test "issue 11317 or-pattern captures reuse one closure with and without specialization" {
    const allocator = std.testing.allocator;
    const source =
        \\get : [A(U64), B(U64)] -> U64
        \\get = |v| match v {
        \\    A(n) | B(n) => (|| n)()
        \\}
        \\main : U64 -> U64
        \\main = |n| get(A(n)) + get(B(n + 1))
    ;
    {
        var lowered = try lowerMonotypeModule(allocator, source);
        defer lowered.deinit(allocator);
        // Alternative values share the closure body, without extra materializations.
        try std.testing.expectEqual(@as(usize, 1), lowered.mono.view().nested_defs.len);
    }
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
        var lowered = try lowerModule(allocator, source, inline_mode);
        defer lowered.deinit(allocator);
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        {
            const result = &lowered.lowered.lir_result;
            var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
            defer static_strings.deinit();
            var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
            defer interpreter.deinit();
            var n: u64 = 5;
            const evaluated = try interpreter.eval(.{
                .proc_id = try rootProc(&lowered.lowered),
                .arg_layouts = &.{.u64},
                .arg_ptr = @ptrCast(&n),
            });
            try std.testing.expectEqual(@as(u64, 11), evaluated.value.read(u64));
        }
        try runtime_env.checkForLeaks();
    }
}

test "issue 12705 an inline lambda calling a capturing local procedure gets one body per enclosing type" {
    const allocator = std.testing.allocator;
    // `h` captures `x`, so each instantiation of `f` has its own `h`. The
    // inline lambda captures nothing itself, but it calls `h`, so each
    // instantiation of `f` needs its own copy of the lambda too.
    const source =
        \\G := {}.{
        \\    f : G, a -> (U64 -> U64)
        \\    f = |_g, x| {
        \\        h = |p| {
        \\            _ = x
        \\            p
        \\        }
        \\        |p| h(p)
        \\    }
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| G.({}).f(1.U8)(n) + G.({}).f("s")(n)
    ;
    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 4), lowered.mono.view().nested_defs.len);
}

test "a local procedure shares one body across enclosing types it does not capture" {
    const allocator = std.testing.allocator;
    // `h` captures only `x`, which is `U8` in both instantiations of `f`.
    // `y` differs between them, but `h` never reads it.
    const source =
        \\G := {}.{
        \\    f : G, a, b -> (U64 -> U64)
        \\    f = |_g, x, y| {
        \\        _ = y
        \\        h = |p| {
        \\            _ = x
        \\            p
        \\        }
        \\        h
        \\    }
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| G.({}).f(1.U8, "a")(n) + G.({}).f(1.U8, 2.U16)(n)
    ;
    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 1), lowered.mono.view().nested_defs.len);
}

test "shared callees are lifted once and never gain spurious captures" {
    // A small diamond call graph: every function calls the one below it twice.
    // Capture collection reuses each callee's solved free set instead of
    // re-walking shared callee bodies, so the closed chain lifts cleanly and no
    // function gains a closure capture. The depth here keeps the surrounding
    // monomorphization cheap while still exercising shared-callee reuse.
    const allocator = std.testing.allocator;
    const depth = 6;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "f0 : U64 -> U64\nf0 = |n| n + 1\n\n");
    var level: usize = 1;
    while (level <= depth) : (level += 1) {
        const chunk = try std.fmt.allocPrint(
            allocator,
            "f{d} : U64 -> U64\nf{d} = |n| {{\n    a = f{d}(n)\n    b = f{d}(n)\n    a + b\n}}\n\n",
            .{ level, level, level - 1, level - 1 },
        );
        defer allocator.free(chunk);
        try source.appendSlice(allocator, chunk);
    }
    const tail = try std.fmt.allocPrint(allocator, "main : U64\nmain = f{d}(0)\n", .{depth});
    defer allocator.free(tail);
    try source.appendSlice(allocator, tail);

    var lifted = try liftModuleAfterSpecConstr(allocator, source.items);
    defer lifted.deinit(allocator);

    // The whole chain survives lifting as distinct closed functions: the diamond
    // is not collapsed, and no function gains spurious closure captures.
    const lifted_fns = lifted.lifted.fnsView();
    try std.testing.expect(lifted_fns.len >= depth);
    for (lifted_fns) |func| {
        try std.testing.expectEqual(@as(u32, 0), func.captures.len);
    }
}

const LirProgram = lir.Program;

const ExpectedHostEvent = union(enum) {
    dbg: []const u8,
    expect_failed,
    crashed: []const u8,
};

fn expectOptimizedHostEvents(
    source: []const u8,
    expected_termination: eval.RuntimeHostEnv.Termination,
    expected: []const ExpectedHostEvent,
) TestError!void {
    const allocator = std.testing.allocator;

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{});
    defer optimized.deinit(allocator);

    var run = try runLoweredWithHostEvents(allocator, &optimized.lowered);
    defer run.deinit(allocator);

    try std.testing.expectEqual(expected_termination, run.termination);
    try std.testing.expectEqual(expected.len, run.events.len);
    for (expected, run.events) |expected_event, actual_event| {
        switch (expected_event) {
            .dbg => |expected_msg| switch (actual_event) {
                .dbg => |actual_msg| try std.testing.expectEqualStrings(expected_msg, actual_msg),
                .expect_failed, .crashed, .effect => return error.TestUnexpectedResult,
            },
            .expect_failed => switch (actual_event) {
                .expect_failed => {},
                .dbg, .crashed, .effect => return error.TestUnexpectedResult,
            },
            .crashed => |expected_msg| switch (actual_event) {
                .crashed => |actual_msg| try std.testing.expectEqualStrings(expected_msg, actual_msg),
                .dbg, .expect_failed, .effect => return error.TestUnexpectedResult,
            },
        }
    }
}

fn collectLirResultProcShape(
    allocator: Allocator,
    result: *const LirProgram.Result,
    proc_id: LIR.LirProcSpecId,
) TestError!ProcShape {
    const proc = result.store.getProcSpec(proc_id);
    var shape = ProcShape{
        .arg_count = result.store.getLocalSpan(proc.args).len,
    };

    const body = proc.body.get() orelse return shape;

    var work = std.ArrayList(LIR.CFStmtId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, body);

    var visited = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer visited.deinit();

    while (work.pop()) |stmt_id| {
        const visited_entry = try visited.getOrPut(stmt_id);
        if (visited_entry.found_existing) continue;

        switch (result.store.getCFStmtImmediate(stmt_id).*) {
            .assign_ref => |stmt| try work.append(allocator, stmt.next),
            .assign_literal => |stmt| try work.append(allocator, stmt.next),
            .init_uninitialized => |stmt| try work.append(allocator, stmt.next),
            .assign_call => |stmt| {
                shape.direct_call_count += 1;
                if (stmt.proc == proc_id) shape.self_call_count += 1;
                try work.append(allocator, stmt.next);
            },
            .assign_call_erased => |stmt| {
                shape.erased_call_count += 1;
                try work.append(allocator, stmt.next);
            },
            .assign_packed_erased_fn => |stmt| {
                shape.packed_erased_fn_count += 1;
                try work.append(allocator, stmt.next);
            },
            .dyn => |stmt| try work.append(allocator, stmt.next),
            .assign_low_level => |stmt| {
                shape.low_level_count += 1;
                if (stmt.op == .list_len) shape.list_len_count += 1;
                if (stmt.op == .list_get_unsafe) shape.list_get_unsafe_count += 1;
                if (stmt.op == .list_with_capacity) shape.list_with_capacity_count += 1;
                if (stmt.op == .list_append_unsafe) shape.list_append_unsafe_count += 1;
                if (stmt.op == .list_reserve) shape.list_reserve_count += 1;
                if (stmt.op == .list_reserve_for_append) shape.list_reserve_for_append_count += 1;
                if (stmt.op == .str_count_utf8_bytes) shape.str_count_utf8_bytes_count += 1;
                if (stmt.op == .str_concat) shape.str_concat_count += 1;
                if (stmt.op == .str_append) shape.str_append_count += 1;
                if (stmt.op == .str_reserve) shape.str_reserve_count += 1;
                if (stmt.op == .box_box) shape.box_box_count += 1;
                if (stmt.op == .box_unbox or stmt.op == .box_unbox_borrowed) shape.box_unbox_count += 1;
                if (stmt.op == .box_prepare_update) shape.box_prepare_update_count += 1;
                if (stmt.op == .ptr_cast) shape.ptr_cast_count += 1;
                if (stmt.op == .ptr_load) shape.ptr_load_count += 1;
                if (stmt.op == .ptr_store) shape.ptr_store_count += 1;
                try work.append(allocator, stmt.next);
            },
            .assign_list => |stmt| try work.append(allocator, stmt.next),
            .assign_struct => |stmt| {
                shape.struct_assign_count += 1;
                try work.append(allocator, stmt.next);
            },
            .assign_tag => |stmt| {
                shape.tag_assign_count += 1;
                try work.append(allocator, stmt.next);
            },
            .store_struct => |stmt| {
                shape.store_struct_count += 1;
                try work.append(allocator, stmt.next);
            },
            .store_tag => |stmt| {
                shape.store_tag_count += 1;
                try work.append(allocator, stmt.next);
            },
            .set_local => |stmt| try work.append(allocator, stmt.next),
            .debug => |stmt| try work.append(allocator, stmt.next),
            .expect => |stmt| try work.append(allocator, stmt.next),
            .incref => |stmt| {
                shape.incref_count += 1;
                try work.append(allocator, stmt.next);
            },
            .decref => |stmt| {
                shape.decref_count += 1;
                try work.append(allocator, stmt.next);
            },
            .decref_if_initialized => |stmt| {
                shape.decref_if_initialized_count += 1;
                try work.append(allocator, stmt.next);
            },
            .free => |stmt| {
                shape.free_count += 1;
                try work.append(allocator, stmt.next);
            },
            .switch_stmt => |stmt| {
                shape.switch_count += 1;
                if (stmt.continuation) |continuation| try work.append(allocator, continuation);
                try work.append(allocator, stmt.default_branch);
                const branches = result.store.getCFSwitchBranches(stmt.branches);
                for (0..branches.len) |index| {
                    try work.append(allocator, GuardedList.at(branches, index).body);
                }
            },
            .switch_initialized_payload => |stmt| {
                shape.switch_count += 1;
                try work.append(allocator, stmt.initialized_branch);
                try work.append(allocator, stmt.uninitialized_branch);
            },
            .str_match => |stmt| {
                try work.append(allocator, stmt.on_match);
                try work.append(allocator, stmt.on_miss);
            },
            .str_match_set => |stmt| {
                shape.str_match_set_count += 1;
                const arms = result.store.getStrMatchArms(stmt.arms);
                for (0..arms.len) |index| {
                    try work.append(allocator, GuardedList.at(arms, index).on_match);
                }
                try work.append(allocator, stmt.on_miss);
            },
            .join => |stmt| {
                shape.join_count += 1;
                shape.max_join_param_count = @max(
                    shape.max_join_param_count,
                    result.store.getLocalSpan(stmt.params).len,
                );
                try work.append(allocator, stmt.body);
                try work.append(allocator, stmt.remainder);
            },
            .jump => {
                shape.jump_count += 1;
            },
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .ret,
            .crash,
            .expect_err,
            => {},
        }
    }

    return shape;
}

fn reachableProcDebugName(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    expected_name: []const u8,
) TestError!bool {
    var work = std.ArrayList(LIR.LirProcSpecId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, try rootProc(lowered));

    var visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer visited.deinit();

    while (work.pop()) |proc_id| {
        const visited_entry = try visited.getOrPut(proc_id);
        if (visited_entry.found_existing) continue;

        if (lowered.lir_result.store.procDebugName(proc_id)) |name| {
            if (std.mem.eql(u8, name, expected_name)) return true;
        }

        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        for (calls) |call| try work.append(allocator, call);
    }
    return false;
}

const PerElementProcSummary = struct {
    count: usize,
    named: bool,
};

fn perElementProcSummary(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    expected_name: ?[]const u8,
) TestError!PerElementProcSummary {
    const store = @constCast(&lowered.lir_result.store);
    var reachable = std.ArrayList(LIR.LirProcSpecId).empty;
    defer reachable.deinit(allocator);
    try reachable.append(allocator, try rootProc(lowered));
    var reachable_visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer reachable_visited.deinit();

    var hot = std.ArrayList(LIR.LirProcSpecId).empty;
    defer hot.deinit(allocator);
    while (reachable.pop()) |proc_id| {
        const proc_entry = try reachable_visited.getOrPut(proc_id);
        if (proc_entry.found_existing) continue;
        const proc_body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;

        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        for (calls) |call| try reachable.append(allocator, call);

        var proc_stmts = try lir.BodyClone.ReachableStmts.init(store, proc_body);
        defer proc_stmts.deinit();
        while (try proc_stmts.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .join or !try containsJumpTo(store, stmt.join.body, stmt.join.id)) continue;
            var loop_stmts = try lir.BodyClone.ReachableStmts.init(store, stmt.join.body);
            defer loop_stmts.deinit();
            while (try loop_stmts.next()) |loop_stmt_id| {
                const loop_stmt = store.getCFStmt(loop_stmt_id);
                if (loop_stmt == .assign_call) try hot.append(allocator, loop_stmt.assign_call.proc);
            }
        }
    }

    var visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer visited.deinit();
    var count: usize = 0;
    var named = false;
    while (hot.pop()) |proc_id| {
        const entry = try visited.getOrPut(proc_id);
        if (entry.found_existing) continue;
        count += 1;
        if (store.procDebugName(proc_id)) |name| {
            if (expected_name) |expected| {
                if (std.mem.eql(u8, name, expected)) named = true;
            }
        }
        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        for (calls) |call| try hot.append(allocator, call);
    }
    return .{ .count = count, .named = named };
}

fn perElementProcDebugName(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    expected_name: []const u8,
) TestError!bool {
    return (try perElementProcSummary(allocator, lowered, expected_name)).named;
}

fn procOrInlineScopeDebugName(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    expected_name: []const u8,
) TestError!bool {
    if (try reachableProcDebugName(allocator, lowered, expected_name)) return true;

    const store = &lowered.lir_result.store;
    for (0..store.cf_stmts.len()) |stmt_index| {
        const stmt_id: LIR.CFStmtId = @fromBackingInt(@intCast(@as(u32, @intCast(stmt_index))));
        const scope_id = store.stmtInlineScope(stmt_id);
        if (scope_id == LIR.InlineScopeId.none) continue;
        const source_name = store.inlineScope(scope_id).source_name;
        if (source_name.isNone()) continue;
        if (std.mem.eql(u8, store.getString(source_name), expected_name)) return true;
    }
    return false;
}

fn reachableProcShapeFieldTotal(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    comptime field_name: []const u8,
) TestError!usize {
    var work = std.ArrayList(LIR.LirProcSpecId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, try rootProc(lowered));

    var visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer visited.deinit();

    var total: usize = 0;
    while (work.pop()) |proc_id| {
        const visited_entry = try visited.getOrPut(proc_id);
        if (visited_entry.found_existing) continue;

        const shape = try collectProcShape(allocator, lowered, proc_id);
        total += @field(shape, field_name);

        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        for (calls) |call| try work.append(allocator, call);
    }
    return total;
}

fn expectReachableProcShapeFieldNoGreater(
    allocator: Allocator,
    iter_lowered: *const lir.CheckedPipeline.LoweredProgram,
    list_lowered: *const lir.CheckedPipeline.LoweredProgram,
    comptime field_name: []const u8,
) TestError!void {
    try expectReachableProcShapeFieldNoGreaterBy(allocator, iter_lowered, list_lowered, field_name, 0);
}

fn expectReachableProcShapeFieldNoGreaterBy(
    allocator: Allocator,
    iter_lowered: *const lir.CheckedPipeline.LoweredProgram,
    list_lowered: *const lir.CheckedPipeline.LoweredProgram,
    comptime field_name: []const u8,
    allowed_extra: usize,
) TestError!void {
    const iter_total = try reachableProcShapeFieldTotal(allocator, iter_lowered, field_name);
    const list_total = try reachableProcShapeFieldTotal(allocator, list_lowered, field_name);
    try std.testing.expect(iter_total <= list_total + allowed_extra);
}

fn expectReachableProcShapeFieldEqual(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    comptime field_name: []const u8,
    expected: usize,
) TestError!void {
    const actual = try reachableProcShapeFieldTotal(allocator, lowered, field_name);
    try std.testing.expectEqual(expected, actual);
}

fn containsJumpTo(
    store: *lir.LirStore,
    body: LIR.CFStmtId,
    target: LIR.JoinPointId,
) TestError!bool {
    var walk = try lir.BodyClone.ReachableStmts.init(store, body);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .jump and stmt.jump.target == target) return true;
    }
    return false;
}

/// Every loop in `body`: more than one when the compiler made versions of a
/// loop.
fn findLoopJoins(
    allocator: Allocator,
    store: *lir.LirStore,
    body: LIR.CFStmtId,
) TestError![]@FieldType(LIR.CFStmt, "join") {
    var walk = try lir.BodyClone.ReachableStmts.init(store, body);
    defer walk.deinit();

    var loops = std.ArrayList(@FieldType(LIR.CFStmt, "join")).empty;
    errdefer loops.deinit(allocator);
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt != .join) continue;
        if (try containsJumpTo(store, stmt.join.body, stmt.join.id)) try loops.append(allocator, stmt.join);
    }
    if (loops.items.len == 0) return error.TestUnexpectedResult;
    return loops.toOwnedSlice(allocator);
}

const PerElementConstructionSummary = struct {
    struct_assign_count: usize = 0,
    tag_assign_count: usize = 0,
    single_variant_tag_assign_count: usize = 0,
    store_struct_count: usize = 0,
    store_tag_count: usize = 0,
};

fn perElementConstructionSummary(
    allocator: Allocator,
    lowered: *lir.CheckedPipeline.LoweredProgram,
) TestError!PerElementConstructionSummary {
    const store = &lowered.lir_result.store;
    const root_body = store.getProcSpecImmediate(try rootProc(lowered)).body.get() orelse return error.MissingRootProcedure;
    const loops = try findLoopJoins(allocator, store, root_body);
    defer allocator.free(loops);

    var bodies = std.ArrayList(LIR.CFStmtId).empty;
    defer bodies.deinit(allocator);
    for (loops) |loop| try bodies.append(allocator, loop.body);

    // A loop inside another is in both bodies.
    var counted = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer counted.deinit();

    var visited_procs = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer visited_procs.deinit();

    var summary = PerElementConstructionSummary{};
    while (bodies.pop()) |body| {
        var walk = try lir.BodyClone.ReachableStmts.init(store, body);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            if ((try counted.getOrPut(stmt_id)).found_existing) continue;
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .assign_struct) summary.struct_assign_count += 1;
            if (stmt == .assign_tag) {
                summary.tag_assign_count += 1;
                const target_layout = lowered.lir_result.layouts.getLayout(store.getLocal(stmt.assign_tag.target).layout_idx);
                if (target_layout.tag == .tag_union and lowered.lir_result.layouts.getTagUnionInfo(target_layout).variants.len == 1) {
                    summary.single_variant_tag_assign_count += 1;
                }
            }
            if (stmt == .store_struct) summary.store_struct_count += 1;
            if (stmt == .store_tag) summary.store_tag_count += 1;
            if (stmt == .assign_call) {
                const entry = try visited_procs.getOrPut(stmt.assign_call.proc);
                if (!entry.found_existing) {
                    const proc_body = store.getProcSpecImmediate(stmt.assign_call.proc).body.get() orelse continue;
                    try bodies.append(allocator, proc_body);
                }
            }
        }
    }
    return summary;
}

fn loopCarriedWrapperCount(allocator: Allocator, lowered: *lir.CheckedPipeline.LoweredProgram) TestError!usize {
    const store = &lowered.lir_result.store;
    const layouts = &lowered.lir_result.layouts;
    const root_body = store.getProcSpecImmediate(try rootProc(lowered)).body.get() orelse return error.MissingRootProcedure;
    const loops = try findLoopJoins(allocator, store, root_body);
    defer allocator.free(loops);
    var count: usize = 0;
    for (loops) |loop| {
        const params = store.getLocalSpan(loop.params);
        for (0..params.len) |index| {
            const param_layout = layouts.getLayout(store.getLocal(GuardedList.at(params, index)).layout_idx);
            if (param_layout.tag == .struct_ or param_layout.tag == .closure) {
                count += 1;
            } else if (param_layout.tag == .tag_union) {
                const info = layouts.getTagUnionInfo(param_layout);
                if (info.variants.len == 1) count += 1;
            }
        }
    }
    return count;
}

fn countLocalDecrefs(
    store: *lir.LirStore,
    body: LIR.CFStmtId,
    target: LIR.LocalId,
) TestError!usize {
    var walk = try lir.BodyClone.ReachableStmts.init(store, body);
    defer walk.deinit();

    var count: usize = 0;
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .decref and stmt.decref.value == target) count += 1;
    }
    return count;
}

// A loop-carried join param is only freshly owned inside the loop body when
// every arrival to the join hands it a new unit. A record whose fields are
// carried through a loop leaves the fields the back edge never rebinds holding
// the value the entry edge produced, so releasing them in the body would run
// one release per iteration against a value that only exists once. `state.b`
// below is exactly such a field: the loop reads only `state.a`, and the back
// edge rebinds only the counter and the accumulator.
//
// Regression: ARC placed every join param owned in the body keep unconditionally,
// so the second iteration released an already-dead list. Debug builds catch this
// as an `arc_certify` panic ("release of unbound local"); optimized builds
// miscompiled into a use-after-free.
test "ARC keeps a loop-invariant record field out of the loop body keep" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { a : List(U64), b : List(U64) }
        \\
        \\count_from : State, U64, List(U64) -> List(U64)
        \\count_from = |state, i, acc|
        \\    if i == 0 acc else count_from(state, i - 1, List.append(acc, List.len(state.a)))
        \\
        \\main : U64
        \\main = List.len(count_from({ a: [1, 2], b: [3, 4] }, 4, [])) + List.len(List.append([], 5.U64))
    ;

    // The second append keeps `List.append` a procedure the loop calls, as
    // slack versioning expects, rather than a single-use body inlined there.
    for ([_]bool{ false, true }) |promote_loop_appends| {
        var lowered = try lowerModuleWithOptions(allocator, source, .wrappers, .{
            .promote_loop_appends = promote_loop_appends,
        });
        defer lowered.deinit(allocator);

        const store = &lowered.lowered.lir_result.store;
        const root_body = store.getProcSpecImmediate(try rootProc(&lowered.lowered)).body.get() orelse return error.MissingRootProcedure;
        var walk = try lir.BodyClone.ReachableStmts.init(store, root_body);
        defer walk.deinit();

        var loop_count: usize = 0;
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .join) continue;
            const loop_join = stmt.join;
            if (!try containsJumpTo(store, loop_join.body, loop_join.id)) continue;
            loop_count += 1;
            const loop_params = store.getLocalSpan(loop_join.params);
            try std.testing.expect(loop_params.len >= 2);

            // The loop never reads `state.b`, so join-parameter pruning keeps
            // it out of the loop's params and it is released before entry.
            // Slack versioning adds a self-looping unchecked copy with the
            // same params. In both versions no loop param is released in the
            // body: `state.a` is loop-invariant and `acc` moves into the append.
            for (0..GuardedList.borrowLen(loop_params)) |index| {
                const param = GuardedList.at(loop_params, index);
                try std.testing.expectEqual(@as(usize, 0), try countLocalDecrefs(store, loop_join.body, param));
            }
        }
        try std.testing.expectEqual(@as(usize, if (promote_loop_appends) 2 else 1), loop_count);
    }
}

// A producer-authored concrete iterator representation must survive ordinary
// procedure returns and all supported static-dispatch invocation forms. Each
// case below must retain `sum_it` as either a reachable proc or an inline scope
// (the debug-name sanity probe), avoid the public `Iter.next` boundary, and
// lower without iterator-state heap or ARC operations.
// A list of number literals is packed image data, which is never released, so
// those cases and the range-backed ones have no decref. The list of tuples is
// built at runtime and keeps exactly the one decref that releases it.
test "iterator producers and delegating wrappers fuse into a scalar loop" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, decrefs: usize, src: []const u8 }{
        .{ .name = "direct List (baseline)", .decrefs = 0, .src =
        \\sum_it : List(U64) -> U64
        \\sum_it = |xs| {
        \\    var $sum = 0
        \\    for x in xs {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it([1, 2, 3])
        },
        .{ .name = "type alias of List", .decrefs = 0, .src =
        \\Nums : List(U64)
        \\
        \\sum_it : Nums -> U64
        \\sum_it = |xs| {
        \\    var $sum = 0
        \\    for x in xs {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it([1, 2, 3])
        },
        .{ .name = "record wrapper with method delegate", .decrefs = 0, .src =
        \\Rows := { items : List(U64) }.{
        \\    iter : Rows -> Iter(U64)
        \\    iter = |rows| rows.items.iter()
        \\}
        \\
        \\sum_it : Rows -> U64
        \\sum_it = |rows| {
        \\    var $sum = 0
        \\    for x in rows {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(Rows.{ items: [1, 2, 3] })
        },
        .{ .name = "tag wrapper with qualified delegate", .decrefs = 0, .src =
        \\Bag(a) := [Items({ entries : List(a) })].{
        \\    iter : Bag(a) -> Iter(a)
        \\    iter = |bag| match bag {
        \\        Bag.Items(data) => List.iter(data.entries)
        \\    }
        \\}
        \\
        \\sum_it : Bag(U64) -> U64
        \\sum_it = |bag| {
        \\    var $sum = 0
        \\    for x in bag {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(Bag.Items({ entries: [1, 2, 3] }))
        },
        .{ .name = "generic record wrapper", .decrefs = 0, .src =
        \\Bag(a) := { entries : List(a) }.{
        \\    iter : Bag(a) -> Iter(a)
        \\    iter = |bag| bag.entries.iter()
        \\}
        \\
        \\sum_it : Bag(U64) -> U64
        \\sum_it = |bag| {
        \\    var $sum = 0
        \\    for x in bag {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(Bag.{ entries: [1, 2, 3] })
        },
        .{ .name = "two-parameter generic tuple wrapper", .decrefs = 1, .src =
        \\Bag(k, v) := { entries : List((k, v)) }.{
        \\    iter : Bag(k, v) -> Iter((k, v))
        \\    iter = |bag| bag.entries.iter()
        \\}
        \\
        \\sum_it : Bag(U64, U64) -> U64
        \\sum_it = |bag| {
        \\    var $sum = 0
        \\    for pair in bag {
        \\        $sum = $sum + pair.0 + pair.1
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(Bag.{ entries: [(1, 10), (2, 20)] })
        },
        .{ .name = "explicit method invocation", .decrefs = 0, .src =
        \\Rows := { items : List(U64) }.{
        \\    iter : Rows -> Iter(U64)
        \\    iter = |rows| rows.items.iter()
        \\}
        \\
        \\sum_it : Rows -> U64
        \\sum_it = |rows| {
        \\    iter = rows.iter()
        \\    var $sum = 0
        \\    for x in iter {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(Rows.{ items: [1, 2, 3] })
        },
        .{ .name = "fully qualified invocation", .decrefs = 0, .src =
        \\Rows := { items : List(U64) }.{
        \\    iter : Rows -> Iter(U64)
        \\    iter = |rows| rows.items.iter()
        \\}
        \\
        \\sum_it : Rows -> U64
        \\sum_it = |rows| {
        \\    iter = Rows.iter(rows)
        \\    var $sum = 0
        \\    for x in iter {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(Rows.{ items: [1, 2, 3] })
        },
        .{ .name = "reverse-list delegate", .decrefs = 0, .src =
        \\Rows := { items : List(U64) }.{
        \\    iter : Rows -> Iter(U64)
        \\    iter = |rows| rows.items.iter_rev()
        \\}
        \\
        \\sum_it : Rows -> U64
        \\sum_it = |rows| {
        \\    var $sum = 0
        \\    for x in rows {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(Rows.{ items: [1, 2, 3] })
        },
        .{ .name = "range delegate", .decrefs = 0, .src =
        \\Span := { first : U8, last : U8 }.{
        \\    iter : Span -> Iter(U8)
        \\    iter = |span| span.first.until(span.last)
        \\}
        \\
        \\sum_it : Span -> U64
        \\sum_it = |span| {
        \\    var $sum = 0
        \\    for x in span {
        \\        $sum = $sum + x.to_u64()
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(Span.{ first: 1, last: 4 })
        },
        .{ .name = "method-syntax ascending range", .decrefs = 0, .src =
        \\sum_it : U8 -> U64
        \\sum_it = |n| {
        \\    var $sum = 0
        \\    for x in 0.U8.until(n) {
        \\        $sum = $sum + x.to_u64()
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it(4)
        },
    };

    for (cases) |c| {
        var opt = try lowerModuleWithProcDebugNames(allocator, c.src, .wrappers);
        defer opt.deinit(allocator);
        if (!try procOrInlineScopeDebugName(allocator, &opt.lowered, "sum_it")) {
            std.debug.print("debug-name sanity probe missing for case: {s}\n", .{c.name});
            return error.TestUnexpectedResult;
        }
        if (try reachableProcDebugName(allocator, &opt.lowered, "Builtin.Iter.next")) {
            std.debug.print("iterator fusion lost for case: {s}\n", .{c.name});
            return error.TestUnexpectedResult;
        }
        inline for (.{
            "box_box_count",
            "erased_call_count",
            "packed_erased_fn_count",
            "list_with_capacity_count",
            "incref_count",
        }) |field_name| {
            const actual = try reachableProcShapeFieldTotal(allocator, &opt.lowered, field_name);
            if (actual != 0) {
                std.debug.print("unexpected {s}={d} for case: {s}\n", .{ field_name, actual, c.name });
                return error.TestUnexpectedResult;
            }
        }
        const actual_decrefs = try reachableProcShapeFieldTotal(allocator, &opt.lowered, "decref_count");
        if (actual_decrefs != c.decrefs) {
            std.debug.print("unexpected decref_count={d} for case: {s}\n", .{ actual_decrefs, c.name });
            return error.TestUnexpectedResult;
        }
        try expectLoweredIterChainAllocatesNothing(allocator, &opt.lowered);
    }
}

/// The iterator loop allocates nothing and appends to no list. It dispatches
/// on which branch built the iterator in `iter_switch_count` switches.
fn expectStaticListIterAppendLoopAvoidsListAppendAllocation(
    iter_source: []const u8,
    list_source: []const u8,
    iter_switch_count: usize,
) TestError!void {
    const allocator = std.testing.allocator;
    var iter_optimized = try lowerModuleWithOptions(allocator, iter_source, .wrappers, .{ .tag_reachability = true });
    defer iter_optimized.deinit(allocator);
    var list_optimized = try lowerModuleWithOptions(allocator, list_source, .wrappers, .{ .tag_reachability = true });
    defer list_optimized.deinit(allocator);

    try expectReachableProcShapeFieldEqual(allocator, &iter_optimized.lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &iter_optimized.lowered, "packed_erased_fn_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &iter_optimized.lowered, "list_with_capacity_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &iter_optimized.lowered, "list_reserve_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &iter_optimized.lowered, "list_reserve_for_append_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &iter_optimized.lowered, "list_append_unsafe_count", 0);
    try expectReachableProcShapeFieldNoGreater(allocator, &iter_optimized.lowered, &list_optimized.lowered, "list_with_capacity_count");
    try expectReachableProcShapeFieldNoGreater(allocator, &iter_optimized.lowered, &list_optimized.lowered, "list_reserve_count");
    try expectReachableProcShapeFieldNoGreater(allocator, &iter_optimized.lowered, &list_optimized.lowered, "list_reserve_for_append_count");
    try expectReachableProcShapeFieldNoGreater(allocator, &iter_optimized.lowered, &list_optimized.lowered, "list_append_unsafe_count");
    try expectReachableProcShapeFieldNoGreater(allocator, &iter_optimized.lowered, &list_optimized.lowered, "box_box_count");
    try expectReachableProcShapeFieldEqual(allocator, &iter_optimized.lowered, "switch_count", iter_switch_count);
}

fn expectNoReachableErasedCallableLowering(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) TestError!void {
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, lowered, "erased_call_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, lowered, "packed_erased_fn_count"));
}

fn expectLoweredIterChainAllocatesNothing(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) TestError!void {
    try expectReachableProcShapeFieldEqual(allocator, lowered, "box_box_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, lowered, "packed_erased_fn_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, lowered, "list_with_capacity_count", 0);
}

fn expectLoweredIterStateHasNoBoxesOrErasedCallables(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) TestError!void {
    try expectReachableProcShapeFieldEqual(allocator, lowered, "box_box_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, lowered, "packed_erased_fn_count", 0);
}

// Repro for https://github.com/roc-lang/roc/issues/10429: numeric ranges
// consumed directly by `for` have scalar state, with no heap or ARC
// operations. All four spellings live in one body so their distinct producer
// representations cannot be accidentally deduplicated.
test "issue 10429 numeric range spellings in one body have no heap or RC operations" {
    const allocator = std.testing.allocator;
    const numeric_types = [_][]const u8{
        "U8",  "I8",  "U16",  "I16",  "U32", "I32",
        "U64", "I64", "U128", "I128", "Dec",
    };

    for (numeric_types) |numeric_type| {
        const source = try std.fmt.allocPrint(allocator,
            \\all_last : {s} -> ({s}, {s}, {s}, {s})
            \\all_last = |n| {{
            \\    var $last = 0.{s}
            \\    for i in {s}.until(0, n) {{
            \\        $last = i
            \\    }}
            \\    until_last = $last
            \\    $last = 0.{s}
            \\    for i in {s}.range_exclusive_to(0, n) {{
            \\        $last = i
            \\    }}
            \\    exclusive_last = $last
            \\    $last = 0.{s}
            \\    for i in {s}.to(0, n) {{
            \\        $last = i
            \\    }}
            \\    to_last = $last
            \\    $last = 0.{s}
            \\    for i in {s}.range_inclusive_to(0, n) {{
            \\        $last = i
            \\    }}
            \\    (until_last, exclusive_last, to_last, $last)
            \\}}
            \\
            \\main : {s} -> ({s}, {s}, {s}, {s})
            \\main = |n| all_last(n)
        , .{
            numeric_type, numeric_type, numeric_type, numeric_type,
            numeric_type, numeric_type, numeric_type, numeric_type,
            numeric_type, numeric_type, numeric_type, numeric_type,
            numeric_type, numeric_type, numeric_type, numeric_type,
            numeric_type, numeric_type,
        });
        defer allocator.free(source);

        var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{
            .tag_reachability = true,
        });
        defer optimized.deinit(allocator);

        if (try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.Iter.next")) {
            std.debug.print("numeric range fusion lost for {s}\n", .{numeric_type});
            return error.TestUnexpectedResult;
        }
        try expectLoweredIterChainAllocatesNothing(allocator, &optimized.lowered);
        try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "incref_count", 0);
        try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "decref_count", 0);
        try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "decref_if_initialized_count", 0);
        try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "free_count", 0);
    }
}

test "issue 11784 range pipelines consumed by Iter.fold and Iter.sum fuse into call-free loops" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, source: []const u8 }{
        .{ .name = "sum", .source =
        \\main : U64 -> U64
        \\main = |n| (0..<n).iter().sum()
        },
        .{ .name = "fold", .source =
        \\main : U64 -> U64
        \\main = |n| (0..<n).iter().fold(0, |acc, x| acc + x)
        },
        .{ .name = "map then fold", .source =
        \\main : U64 -> U64
        \\main = |n| (0..<n).iter().map(|x| x * 2).fold(0, |acc, x| acc + x)
        },
        .{ .name = "two maps then sum", .source =
        \\main : U64 -> U64
        \\main = |n| (0..=n).iter().map(|x| x * 2).map(|x| x + 1).sum()
        },
        .{ .name = "custom source folded by Iter.fold", .source =
        \\main : U64 -> U64
        \\main = |n| Iter.custom(0, Ok(n), |i| if i < n { Ok((i, i + 1)) } else { Err(NoMore) }).map(|x| x * 2).fold(0, |acc, x| acc + x)
        },
        .{ .name = "pipeline passed to a looping consumer", .source =
        \\total : Iter(U64) -> U64
        \\total = |iterator| {
        \\    var $sum = 0
        \\    for item in iterator {
        \\        $sum = $sum + item
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| total((0..<n).iter().map(|x| x * 3))
        },
    };

    for (cases) |case| {
        var optimized = try lowerModuleWithOptions(allocator, case.source, .wrappers, .{});
        defer optimized.deinit(allocator);

        const per_element = try perElementProcSummary(allocator, &optimized.lowered, null);
        if (per_element.count != 0) {
            std.debug.print("{s}: range pipeline kept {d} per-element callees\n", .{ case.name, per_element.count });
            return error.TestUnexpectedResult;
        }
        try expectLoweredIterChainAllocatesNothing(allocator, &optimized.lowered);
    }
}

test "issue 11784 iterators returned through destructured parameters keep their representation" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, source: []const u8 }{
        .{ .name = "record parameter destructure", .source =
        \\count_up = |{ lo, hi }| Iter.custom(lo, Err(Unknown), |i| if i < hi { Ok((i, i + 1)) } else { Err(NoMore) })
        \\
        \\main : U64 -> U64
        \\main = |n| count_up({ lo: 0, hi: n }).map(|x| x * 2).fold(0, |acc, x| acc + x)
        },
        .{ .name = "tuple parameter destructure", .source =
        \\count_up = |(lo, hi)| Iter.custom(lo, Err(Unknown), |i| if i < hi { Ok((i, i + 1)) } else { Err(NoMore) })
        \\
        \\main : U64 -> U64
        \\main = |n| count_up((0, n)).map(|x| x * 2).fold(0, |acc, x| acc + x)
        },
        .{ .name = "nominal method destructuring its receiver", .source =
        \\Span := { lo : U64, hi : U64 }.{
        \\    iter : Span -> Iter(U64)
        \\    iter = |Span.{ lo, hi }| Iter.custom(lo, Err(Unknown), |i| if i < hi { Ok((i, i + 1)) } else { Err(NoMore) })
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| Span.{ lo: 0, hi: n }.iter().map(|x| x * 2).fold(0, |acc, x| acc + x)
        },
    };

    for (cases) |case| {
        var optimized = try lowerModuleWithOptions(allocator, case.source, .wrappers, .{});
        defer optimized.deinit(allocator);
        expectLoweredIterChainAllocatesNothing(allocator, &optimized.lowered) catch |err| {
            std.debug.print("{s}: iterator pipeline allocated\n", .{case.name});
            return err;
        };
    }
}

test "F32 and F64 range syntax fuses without Iter.next" {
    const allocator = std.testing.allocator;
    for ([_][]const u8{ "F32", "F64" }) |numeric_type| {
        const source = try std.fmt.allocPrint(allocator,
            \\all_last : {s} -> ({s}, {s})
            \\all_last = |n| {{
            \\    var $exclusive = 0.0.{s}
            \\    for i in 0.0.{s}..<n {{
            \\        $exclusive = i
            \\    }}
            \\    var $inclusive = 0.0.{s}
            \\    for i in 0.0.{s}..=n {{
            \\        $inclusive = i
            \\    }}
            \\    ($exclusive, $inclusive)
            \\}}
            \\
            \\main : {s} -> ({s}, {s})
            \\main = |n| all_last(n)
        , .{
            numeric_type, numeric_type, numeric_type,
            numeric_type, numeric_type, numeric_type,
            numeric_type, numeric_type, numeric_type,
            numeric_type,
        });
        defer allocator.free(source);

        var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{
            .tag_reachability = true,
        });
        defer optimized.deinit(allocator);

        if (try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.Iter.next")) {
            std.debug.print("floating-point range fusion lost for {s}\n", .{numeric_type});
            return error.TestUnexpectedResult;
        }
        try expectLoweredIterChainAllocatesNothing(allocator, &optimized.lowered);
    }
}

// Optimized loops do not rebuild their iterators every element. Mode `.none`
// inlines nothing, so each element of a range loop calls the step, which
// builds the next iterator; that iterator is a by-value record and allocates
// nothing. `List.fold` is an index loop over the list, so it builds no
// iterator per element at either mode.
test "issue 10991 optimized loops do not rebuild their iterators every element" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, source: []const u8, counted_loop: bool }{
        .{ .name = "range", .counted_loop = true, .source =
        \\main : U64 -> U64
        \\main = |n| {
        \\    var $total = 0.U64
        \\    for d in 1..=n {
        \\        $total = $total + (d % 7)
        \\    }
        \\    $total
        \\}
        },
        .{ .name = "List.fold", .counted_loop = false, .source =
        \\main : U64 -> U64
        \\main = |n| List.repeat(3.U64, n).fold(0.U64, |acc, d| acc + d)
        },
    };

    for (cases) |case| {
        var optimized = try lowerModuleWithOptions(allocator, case.source, .wrappers, .{});
        defer optimized.deinit(allocator);
        if (case.counted_loop) {
            const constructions = try perElementConstructionSummary(allocator, &optimized.lowered);
            try std.testing.expectEqual(@as(usize, 0), constructions.single_variant_tag_assign_count);
            try std.testing.expectEqual(@as(usize, 0), try loopCarriedWrapperCount(allocator, &optimized.lowered));
        }
        try std.testing.expect(!try perElementProcDebugName(allocator, &optimized.lowered, "Builtin.Iter.custom"));

        var ordinary = try lowerModuleWithOptions(allocator, case.source, .none, .{});
        defer ordinary.deinit(allocator);
        try std.testing.expectEqual(case.counted_loop, try perElementProcDebugName(allocator, &ordinary.lowered, "Builtin.Iter.custom"));
        try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "box_box_count", 0);
        if (case.counted_loop) {
            const constructions = try perElementConstructionSummary(allocator, &ordinary.lowered);
            try std.testing.expectEqual(@as(usize, 1), constructions.single_variant_tag_assign_count);
            try std.testing.expectEqual(@as(usize, 1), try loopCarriedWrapperCount(allocator, &ordinary.lowered));
        }
    }
}

test "nested iterator results retain the callee-authored representation" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, source: []const u8 }{
        .{ .name = "record", .source =
        \\wrap : List(U64) -> { it : Iter(U64) }
        \\wrap = |items| { it: items.iter() }
        \\
        \\sum_it : List(U64) -> U64
        \\sum_it = |items| {
        \\    wrapped = wrap(items)
        \\    var $sum = 0
        \\    for x in wrapped.it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it([1, 2, 3])
        },
        .{ .name = "tuple", .source =
        \\wrap : List(U64) -> (Iter(U64), U64)
        \\wrap = |items| (items.iter(), 1)
        \\
        \\sum_it : List(U64) -> U64
        \\sum_it = |items| {
        \\    wrapped = wrap(items)
        \\    var $sum = 0
        \\    for x in wrapped.0 {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it([1, 2, 3])
        },
        .{ .name = "list", .source =
        \\wrap : List(U64) -> List(Iter(U64))
        \\wrap = |items| [items.iter()]
        \\
        \\sum_it : List(U64) -> U64
        \\sum_it = |items| {
        \\    var $sum = 0
        \\    for iter in wrap(items) {
        \\        for x in iter {
        \\            $sum = $sum + x
        \\        }
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it([1, 2, 3])
        },
        .{ .name = "nominal record", .source =
        \\Wrapped := { it : Iter(U64) }
        \\
        \\wrap : List(U64) -> Wrapped
        \\wrap = |items| Wrapped.{ it: items.iter() }
        \\
        \\sum_it : List(U64) -> U64
        \\sum_it = |items| {
        \\    wrapped = wrap(items)
        \\    var $sum = 0
        \\    for x in wrapped.it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_it([1, 2, 3])
        },
        .{ .name = "Try", .source =
        \\wrap : List(U64) -> Try(Iter(U64), [Unavailable])
        \\wrap = |items| Ok(items.iter())
        \\
        \\sum_it : List(U64) -> U64
        \\sum_it = |items| match wrap(items) {
        \\    Ok(iter) => {
        \\        var $sum = 0
        \\        for x in iter {
        \\            $sum = $sum + x
        \\        }
        \\        $sum
        \\    }
        \\    Err(_) => 0
        \\}
        \\
        \\main : U64
        \\main = sum_it([1, 2, 3])
        },
        .{ .name = "match field access", .source =
        \\wrap : List(U64) -> { it : Try(Iter(U64), [Unavailable]) }
        \\wrap = |items| { it: Ok(items.iter()) }
        \\
        \\sum_it : List(U64) -> U64
        \\sum_it = |items| {
        \\    wrapped = wrap(items)
        \\    match wrapped.it {
        \\        Ok(iter) => {
        \\            var $sum = 0
        \\            for x in iter {
        \\                $sum = $sum + x
        \\            }
        \\            $sum
        \\        }
        \\        Err(_) => 0
        \\    }
        \\}
        \\
        \\main : U64
        \\main = sum_it([1, 2, 3])
        },
        .{ .name = "closed direct Try method", .source =
        \\Rows := { items : List(U64) }.{
        \\    wrapped : Rows -> Try(Iter(U64), [Unavailable])
        \\    wrapped = |rows| Ok(rows.items.iter())
        \\}
        \\
        \\sum_it : Rows -> U64
        \\sum_it = |rows| {
        \\    wrapped = rows.wrapped()
        \\    match wrapped {
        \\        Ok(iter) => {
        \\            var $sum = 0
        \\            for x in iter {
        \\                $sum = $sum + x
        \\            }
        \\            $sum
        \\        }
        \\        Err(_) => 0
        \\    }
        \\}
        \\
        \\main : U64
        \\main = sum_it(Rows.{ items: [1, 2, 3] })
        },
    };

    for (cases) |case| {
        var optimized = try lowerModuleWithProcDebugNames(allocator, case.source, .wrappers);
        defer optimized.deinit(allocator);

        if (try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.Iter.next")) {
            std.debug.print("nested iterator result lost representation for {s} wrapper\n", .{case.name});
            return error.TestUnexpectedResult;
        }
        try expectNoReachableErasedCallableLowering(allocator, &optimized.lowered);
    }
}

/// Whether every dispatch plan for `method` in the lowered module (at least
/// one) is `direct_parametric` (true) or every one is `direct_closed`
/// (false); mixed or non-direct plans fail the test.
fn directDispatchPlanIsParametric(
    resources: *const helpers.ParsedResources,
    method: []const u8,
) TestError!bool {
    var found: ?bool = null;
    for (resources.checked_artifact.static_dispatch_plans.plans.items()) |plan| {
        if (!std.mem.eql(u8, resources.checked_artifact.canonical_names.methodNameText(plan.method), method)) continue;
        const parametric = switch (plan.resolution) {
            .direct_parametric => true,
            .direct_closed => false,
            .direct_pending,
            .evidence_dependent,
            .structural,
            .checked_error,
            .@"unreachable",
            => {
                std.debug.print("dispatch plan for {s} is not direct: {s}\n", .{ method, @tagName(plan.resolution) });
                return error.TestUnexpectedResult;
            },
        };
        if (found) |previous| {
            if (previous != parametric) {
                std.debug.print("dispatch plans for {s} classify differently\n", .{method});
                return error.TestUnexpectedResult;
            }
        }
        found = parametric;
    }
    return found orelse error.TestUnexpectedResult;
}

test "polarity: a method row tail is a closed direct plan only when no enclosing scheme quantifies it" {
    // `wrapped`'s annotated error row is implicitly
    // open, so every call instantiates it with a defaultable flex tail. The
    // dispatch in `wrap` shares that tail with `wrap`'s own return row: it is
    // an identity variable of the enclosing template, so the plan stays
    // `direct_parametric` whether or not a caller widens it (the first two
    // cases) and a named extension is a rigid (the third). A tail the body
    // matches away is quantified by nothing and is `direct_closed`, sealed to
    // its row default exactly as it was before polarity. A direct dispatch
    // inside a generalized local (its receiver is concrete; a dispatch on the
    // local's own parameter would be evidence-dependent) is quantified by the
    // local's scheme (scope-chain arm), and a recursive method's
    // self-dispatch shares its tail with the enclosing template's return row:
    // the surviving plan-side clone of that tail maps back to the template
    // root through the store's identity origins (which clone survives is
    // pinned by the checked_artifact.zig unit test "direct dispatch
    // classification follows instantiation clones to the scheme that
    // quantifies them").
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, source: []const u8, parametric: bool }{
        .{ .name = "widened caller", .parametric = true, .source =
        \\Rows := {}.{
        \\    wrapped : Rows -> Try(Str, [Unavailable])
        \\    wrapped = |_| Ok("x")
        \\}
        \\
        \\wrap : Rows -> Try(Str, [Unavailable])
        \\wrap = |rows| rows.wrapped()
        \\
        \\use : Rows -> Try(Str, [Unavailable, Other])
        \\use = |rows| {
        \\    s = wrap(rows)?
        \\    Ok(s)
        \\}
        \\
        \\main : Str
        \\main = {
        \\    s = match use(Rows.{}) {
        \\        Ok(v) => v
        \\        Err(_) => "err"
        \\    }
        \\    dbg s
        \\    s
        \\}
        },
        .{ .name = "own-row caller", .parametric = true, .source =
        \\Rows := {}.{
        \\    wrapped : Rows -> Try(Str, [Unavailable])
        \\    wrapped = |_| Ok("x")
        \\}
        \\
        \\wrap : Rows -> Try(Str, [Unavailable])
        \\wrap = |rows| rows.wrapped()
        \\
        \\use : Rows -> Try(Str, [Unavailable])
        \\use = |rows| {
        \\    s = wrap(rows)?
        \\    Ok(s)
        \\}
        \\
        \\main : Str
        \\main = {
        \\    s = match use(Rows.{}) {
        \\        Ok(v) => v
        \\        Err(_) => "err"
        \\    }
        \\    dbg s
        \\    s
        \\}
        },
        .{ .name = "named extension", .parametric = true, .source =
        \\Rows := {}.{
        \\    wrapped : Rows -> Try(Str, [Unavailable, Missing, ..others])
        \\    wrapped = |_| Ok("x")
        \\}
        \\
        \\wrap : Rows -> Try(Str, [Unavailable, Missing, ..others])
        \\wrap = |rows| rows.wrapped()
        \\
        \\use : Rows -> Try(Str, [Unavailable, Missing, Other])
        \\use = |rows| {
        \\    s = wrap(rows)?
        \\    Ok(s)
        \\}
        \\
        \\main : Str
        \\main = {
        \\    s = match use(Rows.{}) {
        \\        Ok(v) => v
        \\        Err(_) => "err"
        \\    }
        \\    dbg s
        \\    s
        \\}
        },
        .{ .name = "body-local tail", .parametric = false, .source =
        \\Rows := {}.{
        \\    wrapped : Rows -> Try(Str, [Unavailable])
        \\    wrapped = |_| Ok("x")
        \\}
        \\
        \\describe : Rows -> Str
        \\describe = |rows| {
        \\    wrapped = rows.wrapped()
        \\    match wrapped {
        \\        Ok(s) => s
        \\        Err(_) => "err"
        \\    }
        \\}
        \\
        \\main : Str
        \\main = {
        \\    s = describe(Rows.{})
        \\    dbg s
        \\    s
        \\}
        },
        .{ .name = "nested generalized local", .parametric = true, .source =
        \\Rows := {}.{
        \\    wrapped : Rows -> Try(Str, [Unavailable])
        \\    wrapped = |_| Ok("x")
        \\}
        \\
        \\use : Rows -> Try(Str, [Unavailable, Other])
        \\use = |rows| {
        \\    helper = |r| {
        \\        rows2 : Rows
        \\        rows2 = r
        \\        rows2.wrapped()
        \\    }
        \\    s = helper(rows)?
        \\    Ok(s)
        \\}
        \\
        \\main : Str
        \\main = {
        \\    s = match use(Rows.{}) {
        \\        Ok(v) => v
        \\        Err(_) => "err"
        \\    }
        \\    dbg s
        \\    s
        \\}
        },
        .{ .name = "recursive method", .parametric = true, .source =
        \\Rows := { n : U64 }.{
        \\    wrapped : Rows -> Try(Str, [Unavailable])
        \\    wrapped = |rows| if rows.n == 0 Ok("x") else Rows.{ n: rows.n - 1 }.wrapped()
        \\}
        \\
        \\use : Rows -> Try(Str, [Unavailable, Other])
        \\use = |rows| {
        \\    s = rows.wrapped()?
        \\    Ok(s)
        \\}
        \\
        \\main : Str
        \\main = {
        \\    s = match use(Rows.{ n: 2 }) {
        \\        Ok(v) => v
        \\        Err(_) => "err"
        \\    }
        \\    dbg s
        \\    s
        \\}
        },
    };

    for (cases) |case| {
        var optimized = try lowerModule(allocator, case.source, .wrappers);
        defer optimized.deinit(allocator);

        const parametric = try directDispatchPlanIsParametric(&optimized.resources, "wrapped");
        if (parametric != case.parametric) {
            std.debug.print("direct plan classification differed for {s}: expected parametric={}\n", .{ case.name, case.parametric });
            return error.TestUnexpectedResult;
        }

        var run = try runLoweredWithHostEvents(allocator, &optimized.lowered);
        defer run.deinit(allocator);
        try std.testing.expectEqual(eval.RuntimeHostEnv.Termination.returned, run.termination);
        try std.testing.expectEqual(@as(usize, 1), run.events.len);
        switch (run.events[0]) {
            .dbg => |msg| try std.testing.expectEqualStrings("\"x\"", msg),
            .expect_failed, .crashed, .effect => return error.TestUnexpectedResult,
        }
    }
}

test "completed iterator method specs refresh their public lookup keys" {
    const allocator = std.testing.allocator;
    const single_source =
        \\Rows := { items : List(U64) }.{
        \\    iter : Rows -> Iter(U64)
        \\    iter = |rows| rows.items.iter()
        \\}
        \\
        \\sum_once : Rows -> U64
        \\sum_once = |rows| {
        \\    first = rows.iter()
        \\    var $sum = 0
        \\    for x in first {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_once(Rows.{ items: [1, 2, 3] })
    ;
    const source =
        \\Rows := { items : List(U64) }.{
        \\    iter : Rows -> Iter(U64)
        \\    iter = |rows| rows.items.iter()
        \\}
        \\
        \\sum_twice : Rows -> U64
        \\sum_twice = |rows| {
        \\    first = rows.iter()
        \\    var $sum = 0
        \\    for x in first {
        \\        $sum = $sum + x
        \\    }
        \\    second = rows.iter()
        \\    for x in second {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_twice(Rows.{ items: [1, 2, 3] })
    ;

    var optimized = try lowerModuleWithProcDebugNames(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    try std.testing.expect(!try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.Iter.next"));
    try expectNoReachableErasedCallableLowering(allocator, &optimized.lowered);

    const single_counters = try monotypeCountersForModule(allocator, single_source);
    const repeated_counters = try monotypeCountersForModule(allocator, source);
    try std.testing.expectEqual(single_counters.template_misses, repeated_counters.template_misses);
    try std.testing.expect(repeated_counters.template_hits > single_counters.template_hits);
}

test "match locals and field accesses retain their registered scrutinee nodes" {
    const allocator = std.testing.allocator;
    const source =
        \\main : Try(U64, [Unavailable]), { value : Try(U64, [Unavailable]) } -> U64
        \\main = |input, record| {
        \\    local = input
        \\    from_local = match local {
        \\        Ok(value) => value
        \\        Err(_) => 0
        \\    }
        \\    from_field = match record.value {
        \\        Ok(value) => value
        \\        Err(_) => 0
        \\    }
        \\    from_local + from_field
        \\}
    ;

    var lowered = try lowerModule(allocator, source, .wrappers);
    defer lowered.deinit(allocator);
    try expectReachableProcShapeFieldEqual(allocator, &lowered.lowered, "switch_count", 2);
}

// Zero-allocation gate for iterator chains that escape their construction site
// (returned from a function, passed to a non-inlined function, chosen by a
// branch). Range sources carry no list, so a statically-known chain must lower
// to no heap allocation at all: no boxed iterator state, no erased callable
// dispatch, no list allocation. This is the static companion to the runtime
// allocations_at_most=0 gate in eval_iter_alloc_tests.zig, which cannot express
// module-level function definitions. It checks both `.none` and `.wrappers` so
// the gate proves representation-level minting, not opt-only wrapper
// specialization. RED on the recursive-nominal representation (an escaping
// iterator boxes its state in its constructor).
fn expectEscapingIterChainAllocatesNothing(source: []const u8) TestError!void {
    const allocator = std.testing.allocator;

    var ordinary = try lowerModuleWithOptions(allocator, source, .none, .{ .tag_reachability = true });
    defer ordinary.deinit(allocator);
    try expectLoweredIterChainAllocatesNothing(allocator, &ordinary.lowered);

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .tag_reachability = true });
    defer optimized.deinit(allocator);
    try expectLoweredIterChainAllocatesNothing(allocator, &optimized.lowered);
}

test "issue 10348 nominal declaration with unbound annotation does not panic" {
    const allocator = std.testing.allocator;
    const source =
        \\main : {}
        \\main = {}
        \\M := { f : I }
    ;

    var lowered = try lowerModule(allocator, source, .wrappers);
    defer lowered.deinit(allocator);
}

test "iter alloc static: iterator returned from a function is zero-alloc" {
    try expectEscapingIterChainAllocatesNothing(
        \\consume : Iter(U64) -> U64
        \\consume = |it| {
        \\    var $sum = 0.U64
        \\    for x in it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\make : U64 -> Iter(U64)
        \\make = |n| Iter.map((0.U64..<n).iter(), |x| x + 1)
        \\
        \\main : U64
        \\main = consume(make(5))
    );
}

test "iter alloc static: iterator passed to a non-inlined function is zero-alloc" {
    try expectEscapingIterChainAllocatesNothing(
        \\consume : Iter(U64) -> U64
        \\consume = |it| {
        \\    var $sum = 0.U64
        \\    for x in it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = consume(Iter.map((0.U64..<5).iter(), |x| x + 1))
    );
}

test "iter alloc static: branch-chosen iterator is zero-alloc" {
    try expectEscapingIterChainAllocatesNothing(
        \\consume : Iter(U64) -> U64
        \\consume = |it| {
        \\    var $sum = 0.U64
        \\    for x in it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\choose : Bool -> Iter(U64)
        \\choose = |flag|
        \\    if flag {
        \\        Iter.map((0.U64..<5).iter(), |x| x + 1)
        \\    } else {
        \\        Iter.keep_if((0.U64..<5).iter(), |x| x > 2)
        \\    }
        \\
        \\main : U64
        \\main = consume(choose(5.U64 > 0))
    );
}

test "iter alloc static: same adapter with different capture layouts is zero-alloc" {
    try expectEscapingIterChainAllocatesNothing(
        \\Config : { big : U64, small : U64 }
        \\
        \\consume : Iter(U64) -> U64
        \\consume = |it| {
        \\    var $sum = 0.U64
        \\    for x in it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\choose : Bool -> Iter(U64)
        \\choose = |flag| {
        \\    offset = 1.U64
        \\    config : Config
        \\    config = { big: 10, small: 3 }
        \\    if flag {
        \\        Iter.map((0.U64..<5).iter(), |x| x + offset)
        \\    } else {
        \\        Iter.map((0.U64..<5).iter(), |x| x + config.big + config.small)
        \\    }
        \\}
        \\
        \\main : Bool -> U64
        \\main = |flag| consume(choose(flag))
    );
}

// A chain grown by one `map` per loop iteration has no bound on its depth, so
// its step set contains itself; layout's recursion analysis boxes the
// recursive slot, and no callable is erased.
test "iter alloc static: runtime-count map wrapping is a self-containing set behind a recursion box" {
    const allocator = std.testing.allocator;
    const source =
        \\consume : Iter(U64) -> U64
        \\consume = |it| {
        \\    var $sum = 0.U64
        \\    for x in it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\wrap : U64, Iter(U64) -> Iter(U64)
        \\wrap = |count, iterator| {
        \\    var $i = 0.U64
        \\    var $current = iterator
        \\    while $i < count {
        \\        offset = $i
        \\        $current = Iter.map($current, |x| x + offset)
        \\        $i = $i + 1
        \\    }
        \\    $current
        \\}
        \\
        \\main : U64 -> U64
        \\main = |count| consume(wrap(count, (0.U64..<5).iter()))
    ;

    var ordinary = try lowerModuleWithOptions(allocator, source, .none, .{ .tag_reachability = true });
    defer ordinary.deinit(allocator);
    // `Iter.map` and the `Iter.custom` under the range each build their own
    // result record, and each copy of them boxes the recursive step closure
    // it stores.
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "box_box_count", 3);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "packed_erased_fn_count", 0);

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .tag_reachability = true });
    defer optimized.deinit(allocator);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "box_box_count", 8);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "packed_erased_fn_count", 0);
}

// The recursive form of the growing chain: a self-containing set behind a
// recursion box, with no callable erased.
test "iter alloc static: recursive map wrapping is a self-containing set behind a recursion box" {
    const allocator = std.testing.allocator;
    const source =
        \\consume : Iter(U64) -> U64
        \\consume = |it| {
        \\    var $sum = 0.U64
        \\    for x in it {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\wrap : U64, Iter(U64) -> Iter(U64)
        \\wrap = |count, iterator|
        \\    if count == 0 {
        \\        iterator
        \\    } else {
        \\        offset = count
        \\        wrap(count - 1, Iter.map(iterator, |x| x + offset))
        \\    }
        \\
        \\main : U64 -> U64
        \\main = |count| consume(wrap(count, (0.U64..<5).iter()))
    ;

    var ordinary = try lowerModuleWithOptions(allocator, source, .none, .{ .tag_reachability = true });
    defer ordinary.deinit(allocator);
    // `Iter.map` and the `Iter.custom` under the range each build their own
    // result record, and each copy of them boxes the recursive step closure
    // it stores.
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "box_box_count", 3);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "packed_erased_fn_count", 0);

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .tag_reachability = true });
    defer optimized.deinit(allocator);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "box_box_count", 8);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "packed_erased_fn_count", 0);
}

// Statically bounded chains of 10 and 20 adapters both lower flat: each
// adapter instance has its own step set, so nothing is boxed or erased at any
// depth. Sources are generated so the two tests differ only in adapter count.
fn deepStaticChainSource(comptime map_count: usize) []const u8 {
    comptime {
        var source: []const u8 =
            \\main : U64 -> U64
            \\main = |n| {
            \\    i0 = (0.U64..<n).iter()
            \\
        ;
        for (0..map_count) |index| {
            source = source ++ std.fmt.comptimePrint("    i{d} = Iter.map(i{d}, |x| x + 1)\n", .{ index + 1, index });
        }
        source = source ++ std.fmt.comptimePrint("    Iter.fold(i{d}, 0.U64, |acc, x| acc + x)\n}}\n", .{map_count});
        return source;
    }
}

test "iter alloc static: a 10-adapter static chain stays flat" {
    const allocator = std.testing.allocator;
    const source = comptime deepStaticChainSource(10);
    var ordinary = try lowerModuleWithOptions(allocator, source, .none, .{ .tag_reachability = true });
    defer ordinary.deinit(allocator);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "box_box_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "packed_erased_fn_count", 0);
}

test "iter alloc static: a 20-adapter static chain stays flat" {
    const allocator = std.testing.allocator;
    const source = comptime deepStaticChainSource(20);
    var ordinary = try lowerModuleWithOptions(allocator, source, .none, .{ .tag_reachability = true });
    defer ordinary.deinit(allocator);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "box_box_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "erased_call_count", 0);
    try expectReachableProcShapeFieldEqual(allocator, &ordinary.lowered, "packed_erased_fn_count", 0);
}

// The base `[list].iter().fold` must lower with no boxed iterator state and no
// erased callable dispatch: the list literal may allocate its backing store, but
// the iterator itself must carry its step closure inline by value. This asserts
// only the iterator-attributable counts (box_box / erased_call / packed_erased);
// the list's own `list_with_capacity` is expected and not asserted here.
test "iter alloc static: base list fold is zero-alloc" {
    const allocator = std.testing.allocator;
    const source =
        \\main : I64
        \\main = {
        \\    xs = [1.I64, 2, 3, 4, 5]
        \\    Iter.fold(xs.iter(), 0, |a, b| a + b)
        \\}
    ;

    var ordinary = try lowerModuleWithOptions(allocator, source, .none, .{ .tag_reachability = true });
    defer ordinary.deinit(allocator);
    try expectLoweredIterStateHasNoBoxesOrErasedCallables(allocator, &ordinary.lowered);

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .tag_reachability = true });
    defer optimized.deinit(allocator);
    try expectLoweredIterStateHasNoBoxesOrErasedCallables(allocator, &optimized.lowered);
}

fn reachableReturnSlotProcCount(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) TestError!usize {
    var work = std.ArrayList(LIR.LirProcSpecId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, try rootProc(lowered));

    var visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer visited.deinit();

    var count: usize = 0;
    while (work.pop()) |proc_id| {
        const visited_entry = try visited.getOrPut(proc_id);
        if (visited_entry.found_existing) continue;

        const proc = lowered.lir_result.store.getProcSpec(proc_id);
        const args = lowered.lir_result.store.getLocalSpan(proc.args);
        if (proc.ret_layout == .zst and args.len != 0) candidate: {
            const first_arg_layout = lowered.lir_result.layouts.getLayout(
                lowered.lir_result.store.getLocal(GuardedList.at(args, 0)).layout_idx,
            );
            if (first_arg_layout.tag != .ptr) break :candidate;
            const result_layout = lowered.lir_result.layouts.getLayout(first_arg_layout.getIdx());
            if (result_layout.tag != .struct_ and result_layout.tag != .tag_union) break :candidate;
            const shape = try collectProcShape(allocator, lowered, proc_id);
            if (shape.ptr_store_count != 0 or shape.store_struct_count != 0 or shape.store_tag_count != 0) count += 1;
        }

        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        for (calls) |call| try work.append(allocator, call);
    }
    return count;
}

fn localLoopStateIsSplitToTwoLeaves(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count == 2 and
        shape.jump_count >= 2;
}

/// Loop state of a counter and a callable no pass changes: the callable and
/// its captures are the same on every pass, so the loop carries only the
/// counter. The one struct holds the captures for the call after the loop; a
/// loop carrying the record would build one before the loop and one per pass.
fn whileRecordStateCarriesOnlyCounter(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count == 1 and
        shape.jump_count >= 2 and
        shape.struct_assign_count <= 1;
}

fn whileRecordStateWithZeroCaptureCallableIsSpecialized(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count == 1 and
        shape.jump_count >= 2 and
        shape.direct_call_count == 0;
}

fn branchJoinedRecordStateWorkerIsSpecialized(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count == 2 and
        shape.jump_count >= 2 and
        shape.struct_assign_count == 0;
}

fn branchJoinedRecordStateWorkerIsGeneric(shape: ProcShape) bool {
    return shape.self_call_count == 0 and
        shape.join_count >= 1 and
        shape.max_join_param_count == 1 and
        shape.jump_count >= 2;
}

fn expectRangeMapCollectUsesDirectListLoop(source: []const u8) TestError!void {
    const allocator = std.testing.allocator;

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .scoped_gvn = true });
    defer optimized.deinit(allocator);

    try std.testing.expect(!try reachableIterCollectShape(allocator, &optimized.lowered, .specialized));
    try std.testing.expect(!try reachableIterCollectShape(allocator, &optimized.lowered, .generic));
    // One loop runs while the range's remaining length is known and one while
    // it is not, and each appends at two sites: for an item with a next one,
    // and for a last item whose next would overflow. Promotion uses the list
    // length as its fill cursor: it reads the length on entry to each loop, and
    // at each site at the grow guard. A site that is followed by another append
    // also reads it after reserve, to establish the new fill limit. No append
    // follows a last item, so scoped GVN deletes that read there, along with
    // the lengths each loop's exit writes. The known-length append bumps the
    // cursor and keeps the limit.
    try std.testing.expectEqual(@as(usize, 2 + 4 + 2), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_len_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_get_unsafe_count"));
    try std.testing.expectEqual(@as(usize, 1), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_with_capacity_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_reserve_count"));
    try std.testing.expectEqual(@as(usize, 4), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_reserve_for_append_count"));
    try std.testing.expectEqual(@as(usize, 4 * 2), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_append_unsafe_count"));
}

test "user iter method is not recognized as builtin list cursor" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\Bag := [Bag].{
        \\    iter : Bag -> Iter(I64)
        \\    iter = |_| Iter.single(1.I64)
        \\}
        \\
        \\main : I64
        \\main = {
        \\    var $sum = 0.I64
        \\    for item in Bag.Bag {
        \\        $sum = $sum + item
        \\    }
        \\    $sum
        \\}
    , .wrappers);
    defer lowered_source.deinit(allocator);

    const shape = try collectProcShape(allocator, &lowered_source.lowered, try rootProc(&lowered_source.lowered));
    try std.testing.expectEqual(@as(usize, 0), shape.list_len_count);
    try std.testing.expectEqual(@as(usize, 0), shape.list_get_unsafe_count);
}

test "destination baseline: boxed record update reboxes a list and string payload" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\Plant : {
        \\    x : I32,
        \\    label : Str,
        \\}
        \\
        \\Model : {
        \\    tick : U64,
        \\    label : Str,
        \\    plants : List(Plant),
        \\}
        \\
        \\State : [Running(Model), Done(Str)]
        \\
        \\step : Box(State) -> Box(State)
        \\step = |boxed| {
        \\    state = Box.unbox(boxed)
        \\
        \\    next =
        \\        match state {
        \\            Running(model) => {
        \\                plants = List.append(model.plants, { x: 160, label: model.label })
        \\                Running({ ..model, tick: model.tick + 1, plants })
        \\            }
        \\
        \\            Done(msg) => Done(Str.concat(msg, "!"))
        \\        }
        \\
        \\    Box.box(next)
        \\}
        \\
        \\main : Box(State) -> Box(State)
        \\main = |boxed| step(boxed)
    , .wrappers);
    defer lowered_source.deinit(allocator);

    const shape = try collectProcShape(allocator, &lowered_source.lowered, try rootProc(&lowered_source.lowered));

    try std.testing.expectEqual(@as(usize, 1), shape.box_unbox_count);
    try std.testing.expectEqual(@as(usize, 1), shape.box_box_count);
    try std.testing.expect(shape.struct_assign_count >= 2);
    try std.testing.expect(shape.tag_assign_count >= 2);
}

test "destination phase 3: direct boxed update wrapper keeps aggregate ownership explicit" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\Model : {
        \\    tick : U64,
        \\    label : Str,
        \\}
        \\
        \\update : Model -> Model
        \\update = |model| {
        \\    tick = model.tick + 1
        \\    { ..model, tick }
        \\}
        \\
        \\step : Box(Model) -> Box(Model)
        \\step = |boxed| Box.box(update(Box.unbox(boxed)))
        \\
        \\main : Box(Model) -> Box(Model)
        \\main = |boxed| step(boxed)
    , .wrappers);
    defer lowered_source.deinit(allocator);

    const root_shape = try collectProcShape(allocator, &lowered_source.lowered, try rootProc(&lowered_source.lowered));

    try std.testing.expectEqual(@as(usize, 1), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "box_unbox_count"));
    try std.testing.expectEqual(@as(usize, 1), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "box_box_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "box_prepare_update_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "ptr_cast_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "ptr_load_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "ptr_store_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "store_struct_count"));
    try std.testing.expectEqual(@as(usize, 0), root_shape.ptr_store_count);
    try std.testing.expectEqual(@as(usize, 0), try reachableReturnSlotProcCount(allocator, &lowered_source.lowered));
}

test "destination phase 3: effectful boxed update wrapper keeps aggregate ownership explicit" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\Model : {
        \\    tick : U64,
        \\    label : Str,
        \\}
        \\
        \\update! : Model => Model
        \\update! = |model| {
        \\    tick = model.tick + 1
        \\    { ..model, tick }
        \\}
        \\
        \\main : Box(Model) => Box(Model)
        \\main = |boxed| Box.box(update!(Box.unbox(boxed)))
    , .wrappers);
    defer lowered_source.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 1), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "box_unbox_count"));
    try std.testing.expectEqual(@as(usize, 1), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "box_box_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &lowered_source.lowered, "box_prepare_update_count"));
}

test "destination baseline: boxed lambda is packed then boxed" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\Formatter : U64 -> Str
        \\
        \\make : Str -> Box(Formatter)
        \\make = |prefix| Box.box(|n| Str.concat(prefix, U64.to_str(n)))
        \\
        \\main : Str -> Box(Formatter)
        \\main = |prefix| make(prefix)
    , .none);
    defer lowered_source.deinit(allocator);

    const make_proc = try rootDirectCallTarget(allocator, &lowered_source.lowered);
    const shape = try collectProcShape(allocator, &lowered_source.lowered, make_proc);

    try std.testing.expectEqual(@as(usize, 1), shape.packed_erased_fn_count);
}

test "destination baseline: large record return feeds a record update" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\Big : {
        \\    label : Str,
        \\    items : List(U64),
        \\    a : U64,
        \\    b : U64,
        \\    c : U64,
        \\    d : U64,
        \\    e : U64,
        \\}
        \\
        \\make_big : Str, U64 -> Big
        \\make_big = |label, n| {
        \\    label,
        \\    items: [n, n + 1],
        \\    a: n,
        \\    b: n + 1,
        \\    c: n + 2,
        \\    d: n + 3,
        \\    e: n + 4,
        \\}
        \\
        \\change_big : Str, U64 -> Big
        \\change_big = |label, n| { ..make_big(label, n), e: n + 5 }
        \\
        \\main : Str, U64 -> Big
        \\main = |label, n| change_big(label, n)
    , .none);
    defer lowered_source.deinit(allocator);

    const change_proc = try rootDirectCallTarget(allocator, &lowered_source.lowered);
    const shape = try collectProcShape(allocator, &lowered_source.lowered, change_proc);

    try std.testing.expect(shape.direct_call_count >= 1);
    try std.testing.expect(shape.struct_assign_count >= 1);
}

// Ported pending iterator redesign: StrAppend remains out of the production
// pipeline until variant generation has a size cost model.

// Ported pending iterator redesign: the materialize-inline plan decision this test asserts is not part of the current inline plan.
// test "call value wrapper is optimized-inline eligible but not materialize-inline eligible" {
//     try expectInlinePlanDecisions(
//         \\callee : U64 -> U64
//         \\callee = |x| x + 1
//         \\
//         \\apply : (U64 -> U64), U64 -> U64
//         \\apply = |fn, x| fn(x)
//         \\
//         \\main : U64
//         \\main = apply(callee, 41)
//     , "apply", true, false);
// }

// Ported pending iterator redesign: the materialize-inline plan decision this test asserts is not part of the current inline plan.
// test "simple direct low-level wrapper is materialize-inline eligible" {
//     try expectInlinePlanDecisions(
//         \\callee : U64 -> U64
//         \\callee = |x| x + 1
//         \\
//         \\main : U64 -> U64
//         \\main = |x| callee(x)
//     , "callee", true, true);
// }

// Ported pending iterator redesign: the current inline plan deliberately
// excludes functions with captures, even when every capture is an inline input.
// Re-enable this when the inline plan represents capture substitution.
// ─── TRMC pass outcomes through the full pipeline ───

test "plant iter pipeline collect uses direct range map list loop" {
    try expectRangeMapCollectUsesDirectListLoop(
        \\Plant : { seed : I64 }
        \\
        \\random_plant : I64 -> Plant
        \\random_plant = |seed| { seed: seed }
        \\
        \\starting_plants : () -> List(Plant)
        \\starting_plants = || {
        \\    (0.I64..=15)
        \\        .iter()
        \\        .map(|i| random_plant(i * 12))
        \\        .collect()
        \\}
        \\
        \\main : () -> List(Plant)
        \\main = || starting_plants()
    );
}

test "direct range map collect uses direct list loop" {
    try expectRangeMapCollectUsesDirectListLoop(
        \\Plant : { seed : I64 }
        \\
        \\random_plant : I64 -> Plant
        \\random_plant = |seed| { seed: seed }
        \\
        \\main : () -> List(Plant)
        \\main = ||
        \\    Iter.collect(
        \\        Iter.map((0.I64..=15).iter(), |i| random_plant(i * 12)),
        \\    )
    );
}

test "non-inlined call list argument keeps let-bound leaves available" {
    // A boundary call cannot be inlined, so its arguments must materialize as
    // ordinary public values. A list argument whose elements are let-bound
    // locals must keep those bindings available (or substituted) when the
    // boundary materializes inside nested inlining.
    const allocator = std.testing.allocator;
    var optimized = try lowerModule(allocator,
        \\len_rec : List(U64), U64 -> U64
        \\len_rec = |bytes, acc| {
        \\    match bytes {
        \\        [] => acc
        \\        [_, .. as rest] => len_rec(rest, acc + 1)
        \\    }
        \\}
        \\
        \\countdown : U64 -> U64
        \\countdown = |x| if x == 0 1 else countdown(x - 1)
        \\
        \\save : U64 -> U64
        \\save = |frame| {
        \\    data = U64.bitwise_and(frame, 255)
        \\    other = countdown(3)
        \\    len_rec([data, other], 0)
        \\}
        \\
        \\init : { frame : U64 } -> U64
        \\init = |state| {
        \\    frame_count = state.frame
        \\    save(frame_count)
        \\}
        \\
        \\step : { frame : U64 }, U64 -> U64
        \\step = |state, mode| {
        \\    if mode == 1 {
        \\        init(state)
        \\    } else {
        \\        0
        \\    }
        \\}
        \\
        \\main : U64
        \\main = step({ frame: 9 }, 1)
    , .wrappers);
    defer optimized.deinit(allocator);
}

test "multi-use match binding emits branch bodies once" {
    // A control-flow value re-emits its branch bodies wherever it
    // materializes, so a let-bound match consumed by more than one
    // materializing use must be emitted once at its binding statement and
    // referenced; otherwise every use duplicates every branch body.
    const allocator = std.testing.allocator;
    var optimized = try lowerModule(allocator,
        \\route : U64 -> U64
        \\route = |x| {
        \\    if x > 3 {
        \\        return 0
        \\    }
        \\    x + 1
        \\}
        \\
        \\label : U64 -> Str
        \\label = |n| {
        \\    state = match route(n) {
        \\        0 => Str.concat("a", "0")
        \\        1 => Str.concat("b", "1")
        \\        2 => Str.concat("c", "2")
        \\        _ => Str.concat("d", "?")
        \\    }
        \\    Str.concat(state, state)
        \\}
        \\
        \\main : Str
        \\main = label(9)
    , .wrappers);
    defer optimized.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 5), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "str_concat_count"));
}

fn orPatternArmSource(comptime outer_arms: []const u8) []const u8 {
    return
    \\classify : U64 -> [A, B, C, D, E, F, Z]
    \\classify = |n| match n {
    \\    0 => A
    \\    1 => B
    \\    2 => C
    \\    3 => D
    \\    4 => E
    \\    5 => F
    \\    _ => Z
    \\}
    \\
    \\label : U64, Str -> Str
    \\label = |n, s| match classify(n) {
    \\
    ++ outer_arms ++
        \\}
        \\
        \\main : U64, Str -> Str
        \\main = |n, s| label(n, s)
    ;
}

const or_pattern_arm_body =
    \\match s {
    \\        "k0" => Str.concat("line 00", s)
    \\        "k1" => Str.concat("line 01", s)
    \\        "k2" => Str.concat("line 02", s)
    \\        "k3" => Str.concat("line 03", s)
    \\        _ => ""
    \\    }
;

test "issue 12903 an or-pattern arm body is emitted once regardless of alternative count" {
    // repro for https://github.com/roc-lang/roc/issues/12903
    // A match arm whose pattern is `A | B | C | D | E | F` must lower its
    // body once, exactly like the equivalent `_` arm, rather than once per
    // alternative.
    const allocator = std.testing.allocator;

    var or_pattern = try lowerModule(allocator, orPatternArmSource(
        "    A | B | C | D | E | F => " ++ or_pattern_arm_body ++ "\n    Z => \"\"\n",
    ), .none);
    defer or_pattern.deinit(allocator);

    var wildcard = try lowerModule(allocator, orPatternArmSource(
        "    Z => \"\"\n    _ => " ++ or_pattern_arm_body ++ "\n",
    ), .none);
    defer wildcard.deinit(allocator);

    const wildcard_concats = try reachableProcShapeFieldTotal(allocator, &wildcard.lowered, "str_concat_count");
    try std.testing.expect(wildcard_concats > 0);
    try std.testing.expectEqual(wildcard_concats, try reachableProcShapeFieldTotal(allocator, &or_pattern.lowered, "str_concat_count"));
    try std.testing.expectEqual(
        try reachableProcShapeFieldTotal(allocator, &wildcard.lowered, "str_match_set_count"),
        try reachableProcShapeFieldTotal(allocator, &or_pattern.lowered, "str_match_set_count"),
    );
}

test "issue 12903 shared arms preserve guards captures state and producer values" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { source: []const u8, expected: [2]u64 }{
        .{
            .source =
            \\main : U64 -> U64
            \\main = |n| {
            \\    var $sum = n
            \\    match (0.U64, n) {
            \\        (x, _) | (_, x) if x > 0 => {
            \\            value = (|| x)()
            \\            $sum = $sum + value
            \\        }
            \\        _ => {}
            \\    }
            \\    $sum
            \\}
            ,
            .expected = .{ 0, 10 },
        },
        .{
            .source =
            \\main : U64 -> U64
            \\main = |n| {
            \\    var $seen = 0.U64
            \\    match (n, n) {
            \\        (x, _) | (_, x) if {
            \\            $seen = $seen + 1
            \\            True
            \\        } => {
            \\            $seen = $seen + x
            \\        }
            \\        _ => {}
            \\    }
            \\    $seen
            \\}
            ,
            .expected = .{ 1, 6 },
        },
        .{
            .source =
            \\get : [A(Str, List(U64)), B(List(U64), Str)] -> U64
            \\get = |v| match v {
            \\    A(s, xs) | B(xs, s) => (|| s.concat("!").to_utf8().len() + xs.len() + (xs.get(0) ?? 0))()
            \\}
            \\main : U64 -> U64
            \\main = |n| {
            \\    s = n.to_str().concat("01234567890123456789012345678901")
            \\    xs = [n, n + 1]
            \\    get(A(s, xs)) + get(B(xs, s))
            \\}
            ,
            .expected = .{ 72, 82 },
        },
        .{
            .source =
            \\get : [A(U64 -> U64), B(U64 -> U64)], U64 -> U64
            \\get = |v, n| match v {
            \\    A(f) | B(f) => f(n)
            \\}
            \\main : U64 -> U64
            \\main = |n| get(A(|x| x + n), 1) + get(B(|x| x * 2), n)
            ,
            .expected = .{ 1, 16 },
        },
        .{
            .source =
            \\get : [A(Iter(U64)), B(Iter(U64))] -> U64
            \\get = |v| match v {
            \\    A(items) | B(items) => items.sum()
            \\}
            \\main : U64 -> U64
            \\main = |n| get(
            \\    if n == 0 A([n].iter())
            \\    else B([n, n + 1].iter().map(|x| x + 1)),
            \\)
            ,
            .expected = .{ 0, 13 },
        },
        .{
            .source =
            \\get : [A({ head : U64, tail : U64 }), B({ head : U64, tail : U64 })] -> U64
            \\get = |v| match v {
            \\    A({ head, ..rest }) | B({ head, ..rest }) if rest.tail > 0 => head + rest.tail
            \\    _ => 0
            \\}
            \\main : U64 -> U64
            \\main = |n| get(A({ head: n, tail: 2 })) + get(B({ head: 3, tail: n }))
            ,
            .expected = .{ 2, 15 },
        },
        .{
            .source =
            \\get : [A([], U64), B(U64), C(U64)] -> U64
            \\get = |v| match v {
            \\    A(_, x) | B(x) | C(x) => (|| x)()
            \\}
            \\main : U64 -> U64
            \\main = |n| get(B(n)) + get(C(n + 1))
            ,
            .expected = .{ 1, 11 },
        },
    };
    for (cases, 0..) |case, index| {
        errdefer std.debug.print("shared arm case {d}\n", .{index});
        for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
            var lowered = try lowerModule(allocator, case.source, inline_mode);
            defer lowered.deinit(allocator);
            var runtime_env = eval.RuntimeHostEnv.init(allocator);
            defer runtime_env.deinit();
            {
                const result = &lowered.lowered.lir_result;
                var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
                defer static_strings.deinit();
                var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
                defer interpreter.deinit();
                for ([_]u64{ 0, 5 }, case.expected) |input, expected| {
                    var n = input;
                    const evaluated = try interpreter.eval(.{
                        .proc_id = try rootProc(&lowered.lowered),
                        .arg_layouts = &.{.u64},
                        .arg_ptr = @ptrCast(&n),
                    });
                    try std.testing.expectEqual(expected, evaluated.value.read(u64));
                }
            }
            try runtime_env.checkForLeaks();
        }
    }
}

test "boundary field access projects private leaf branch" {
    // A record consumed only through demanded field accesses splits into a
    // sparse private product, and an if branch whose value is an opaque call
    // result is carried whole as a private leaf. A boundary argument that
    // projects a field from such an if value must project through every
    // branch—including the leaf branch, whose field is an ordinary field
    // access on the carried public value—rather than materialize the
    // sparse receiver whole.
    const allocator = std.testing.allocator;
    var optimized = try lowerModule(allocator,
        \\countdown : U64 -> U64
        \\countdown = |x| {
        \\    if x > 3 {
        \\        return 0
        \\    }
        \\    x + 1
        \\}
        \\
        \\load : U64 -> { score : U64, hi : U64, pad : U64 }
        \\load = |seed| {
        \\    if seed == 0 {
        \\        { score: 0, hi: 1, pad: 2 }
        \\    } else {
        \\        load(seed - 1)
        \\    }
        \\}
        \\
        \\use : { score : U64, hi : U64, pad : U64 }, U64 -> U64
        \\use = |state, mode| {
        \\    match countdown(state.score) {
        \\        1 => state.hi + mode
        \\        other => other
        \\    }
        \\}
        \\
        \\main : U64
        \\main = {
        \\    state = if countdown(3) == 1 {
        \\        { score: 10, hi: 20, pad: 30 }
        \\    } else {
        \\        load(7)
        \\    }
        \\    use(state, 1)
        \\}
    , .wrappers);
    defer optimized.deinit(allocator);
}

test "issue 12922 aggregate snapshots and shared arms execute on native and wasm" {
    const allocator = std.testing.allocator;
    const source =
        \\{
        \\    read = |v| match v {
        \\        A({ label, value }) | B({ label, value }) if label != "" => {
        \\            saved = { label, value }
        \\            replaced = { ..saved, value: saved.value + 1 }
        \\            saved.value + replaced.value
        \\        }
        \\        _ => 0
        \\    }
        \\    records = [{ label: "left", value: 5.U64 }, { label: "right", value: 7 }]
        \\    var $total = 0.U64
        \\    for record in records {
        \\        $total = $total + read(A(record)) + read(B(record))
        \\    }
        \\    $total
        \\}
    ;
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var compiled = try eval.Inspected.compileInspectedProgramWithOptions(
            allocator,
            std.testing.io,
            .expr,
            source,
            &.{},
            .{
                .pre_published_builtin = try sharedPrePublishedBuiltin(),
                .specialization_strategy = strategy,
            },
        );
        defer compiled.deinit(allocator);
        const native = try eval.Inspected.devEvaluatorInspectedStr(allocator, &compiled.lowered);
        defer allocator.free(native);
        try std.testing.expectEqualStrings("52", native);
        inline for (.{ .default, .v1 }) |cpu| {
            const wasm = try eval.Inspected.wasmRunAt(allocator, &compiled.wasm_lowered.?, cpu);
            defer allocator.free(wasm.output);
            try std.testing.expectEqualStrings("52", wasm.output);
        }
    }
}

test "local iterator append loop demands step captures across states" {
    // The append step callable's appended-item capture is demanded only
    // through the step-result `item` demand observed inside the loop body.
    // That observation must reach the owning loop demand node so the state
    // key carries the capture; otherwise the state callable is reconstructed
    // without a capture its body demands.
    const allocator = std.testing.allocator;
    var optimized = try lowerModule(allocator,
        \\Point : { x : I64 }
        \\
        \\points : () -> Iter(Point)
        \\points = || [{ x: 1.I64 }, { x: 2 }].iter().append({ x: 3 })
        \\
        \\main : I64
        \\main = {
        \\    iter = points()
        \\    var $sum = 0.I64
        \\    for point in iter {
        \\        $sum = $sum + point.x
        \\    }
        \\    $sum
        \\}
    , .wrappers);
    defer optimized.deinit(allocator);

    try expectNoReachableErasedCallableLowering(allocator, &optimized.lowered);
}

test "imported iterator producer keeps finite step callables" {
    const allocator = std.testing.allocator;
    const producer_module =
        \\Points := [].{
        \\    Point : { x : I64 }
        \\
        \\    points : () -> Iter(Point)
        \\    points = || [{ x: 1.I64 }, { x: 2 }].iter().append({ x: 3 })
        \\}
    ;
    const source =
        \\import Points
        \\
        \\main : I64
        \\main = {
        \\    iter = Points.points()
        \\    var $sum = 0.I64
        \\    for point in iter {
        \\        $sum = $sum + point.x
        \\    }
        \\    $sum
        \\}
    ;

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .imports = &.{.{ .name = "Points", .source = producer_module }},
    });
    defer optimized.deinit(allocator);

    try expectNoReachableErasedCallableLowering(allocator, &optimized.lowered);
}

test "static list iter_rev loop eliminates the public iterator boundary" {
    const allocator = std.testing.allocator;
    const source =
        \\sum_backwards : U64 -> I64
        \\sum_backwards = |extra| {
        \\    base = [11, 13, 3, 11]
        \\
        \\    points =
        \\        if extra == 2 {
        \\            base.append(2).append(7)
        \\        } else {
        \\            base
        \\        }
        \\
        \\    var $sum = 0
        \\    for x in points.iter_rev() {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : I64
        \\main = sum_backwards(2)
    ;

    var optimized = try lowerModuleWithProcDebugNames(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    try std.testing.expect(!try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.List.iter_rev"));
    try std.testing.expect(!try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.Iter.next"));
}

test "Dict and Set iteration inherit the minted list representation" {
    const allocator = std.testing.allocator;
    const dict_source =
        \\sum_dict : U64 -> U64
        \\sum_dict = |extra| {
        \\    d = Dict.single(1.U64, 10.U64).insert(extra, 20)
        \\
        \\    var $sum = 0
        \\    for (k, v) in d.iter() {
        \\        $sum = $sum + k + v
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_dict(2)
    ;
    const set_source =
        \\sum_set : U64 -> U64
        \\sum_set = |extra| {
        \\    s = Set.from_list([1.U64, 2, extra])
        \\
        \\    var $sum = 0
        \\    for x in s.iter_rev() {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_set(3)
    ;

    var dict_optimized = try lowerModuleWithProcDebugNames(allocator, dict_source, .wrappers);
    defer dict_optimized.deinit(allocator);
    var set_optimized = try lowerModuleWithProcDebugNames(allocator, set_source, .wrappers);
    defer set_optimized.deinit(allocator);

    // The `Dict.iter` / `Set.iter_rev` procedures themselves may survive as a
    // call: their bodies unwrap the nominal and hand back the backing list,
    // which happens once when the iterator is built rather than once per step.
    // What must not survive is the stepping machinery—a reachable `Iter.next`
    // would mean the loop is running against the public iterator boundary
    // instead of the minted representation.
    for ([_][]const u8{ "Builtin.List.iter", "Builtin.Iter.next" }) |name| {
        const reachable = try reachableProcDebugName(allocator, &dict_optimized.lowered, name);
        if (reachable) std.debug.print("STILL REACHABLE dict: {s}\n", .{name});
        try std.testing.expect(!reachable);
    }
    for ([_][]const u8{ "Builtin.List.iter_rev", "Builtin.Iter.next" }) |name| {
        const reachable = try reachableProcDebugName(allocator, &set_optimized.lowered, name);
        if (reachable) std.debug.print("STILL REACHABLE set: {s}\n", .{name});
        try std.testing.expect(!reachable);
    }
}

test "closed Dict and Set receivers stay hoist roots and their loops call no iterator step" {
    const allocator = std.testing.allocator;
    // The receivers are fully closed, so the checker's static-data hoisting
    // applies. The delegating `.iter()`/`.iter_rev()` dispatch must leave the
    // collection as the hoist root instead of becoming one itself; a hoisted
    // dispatch result would step through the public iterator boundary.
    const dict_source =
        \\sum_dict : U64 -> U64
        \\sum_dict = |seed| {
        \\    d = Dict.single(1.U64, 10.U64).insert(2, 20)
        \\
        \\    var $sum = seed
        \\    for (k, v) in d.iter() {
        \\        $sum = $sum + k + v
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_dict(7)
    ;
    const set_source =
        \\sum_set : U64 -> U64
        \\sum_set = |seed| {
        \\    s = Set.from_list([1.U64, 2, 3])
        \\
        \\    var $sum = seed
        \\    for x in s.iter_rev() {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_set(7)
    ;

    var dict_optimized = try lowerModuleWithProcDebugNames(allocator, dict_source, .wrappers);
    defer dict_optimized.deinit(allocator);
    var set_optimized = try lowerModuleWithProcDebugNames(allocator, set_source, .wrappers);
    defer set_optimized.deinit(allocator);

    for ([_][]const u8{"Builtin.Iter.next"}) |name| {
        const reachable = try reachableProcDebugName(allocator, &dict_optimized.lowered, name);
        if (reachable) std.debug.print("STILL REACHABLE closed dict: {s}\n", .{name});
        try std.testing.expect(!reachable);
    }
    for ([_][]const u8{"Builtin.Iter.next"}) |name| {
        const reachable = try reachableProcDebugName(allocator, &set_optimized.lowered, name);
        if (reachable) std.debug.print("STILL REACHABLE closed set: {s}\n", .{name});
        try std.testing.expect(!reachable);
    }
}

test "static list iter append loop eliminates public iter adapters but not the record constructor" {
    const allocator = std.testing.allocator;
    const iter_source =
        \\Point : { x : I64, y : I64 }
        \\
        \\sum_points : U64 -> I64
        \\sum_points = |anim_index| {
        \\    base_points = [
        \\        { x: 11, y: 2 },
        \\        { x: 13, y: 3 },
        \\        { x: 3, y: 5 },
        \\        { x: 11, y: 6 },
        \\    ].iter()
        \\
        \\    collision_points =
        \\        if anim_index == 2 {
        \\            base_points.append({ x: 2, y: 1 }).append({ x: 7, y: 1 })
        \\        } else if anim_index == 1 {
        \\            base_points.append({ x: 2, y: 2 })
        \\        } else {
        \\            base_points
        \\        }
        \\
        \\    var $sum = 0
        \\    for { x, y } in collision_points {
        \\        $sum = $sum + x + y
        \\    }
        \\    $sum
        \\}
        \\
        \\main : I64
        \\main = sum_points(2)
    ;
    const list_source =
        \\Point : { x : I64, y : I64 }
        \\
        \\sum_points : U64 -> I64
        \\sum_points = |anim_index| {
        \\    base_points = [
        \\        { x: 11, y: 2 },
        \\        { x: 13, y: 3 },
        \\        { x: 3, y: 5 },
        \\        { x: 11, y: 6 },
        \\    ]
        \\
        \\    collision_points =
        \\        if anim_index == 2 {
        \\            base_points.append({ x: 2, y: 1 }).append({ x: 7, y: 1 })
        \\        } else if anim_index == 1 {
        \\            base_points.append({ x: 2, y: 2 })
        \\        } else {
        \\            base_points
        \\        }
        \\
        \\    var $sum = 0
        \\    for { x, y } in collision_points {
        \\        $sum = $sum + x + y
        \\    }
        \\    $sum
        \\}
        \\
        \\main : I64
        \\main = sum_points(2)
    ;

    var iter_optimized = try lowerModuleWithProcDebugNames(allocator, iter_source, .wrappers);
    defer iter_optimized.deinit(allocator);
    var list_optimized = try lowerModuleWithProcDebugNames(allocator, list_source, .wrappers);
    defer list_optimized.deinit(allocator);

    try std.testing.expect(!try reachableProcDebugName(allocator, &iter_optimized.lowered, "Builtin.List.iter"));
    try std.testing.expect(!try reachableProcDebugName(allocator, &iter_optimized.lowered, "Builtin.Iter.append"));
    // The branch-chosen iterator allocates nothing.
    try expectReachableProcShapeFieldEqual(allocator, &iter_optimized.lowered, "box_box_count", 0);
    try std.testing.expect(!try reachableProcDebugName(allocator, &list_optimized.lowered, "Builtin.Iter.append"));
}

// Ported pending iterator redesign: post_check_stats.optimized_contexts instrumentation is not part of the current pipeline.
// test "post-check lowering mode constructs optimized context only in optimized mode" {
//     const allocator = std.testing.allocator;
//     const source =
//         \\main : U64
//         \\main = 0
//     ;
//
//     var optimized = try lowerModule(allocator, source, .wrappers);
//     defer optimized.deinit(allocator);
//     var ordinary = try lowerModule(allocator, source, .none);
//     defer ordinary.deinit(allocator);
//
//     try std.testing.expectEqual(@as(u32, 1), optimized.lowered.post_check_stats.optimized_contexts);
//     try std.testing.expectEqual(@as(u32, 0), ordinary.lowered.post_check_stats.optimized_contexts);
// }

// Ported pending iterator redesign: post_check_stats.optimized_contexts instrumentation is not part of the current pipeline.
// test "checking finalization lowering constructs no optimized context" {
//     const allocator = std.testing.allocator;
//     const source =
//         \\main : U64
//         \\main = 0
//     ;
//
//     var lowered = try lowerModuleWithOptions(allocator, source, .none, .{
//         .checked_module_state = .checking_finalization,
//     });
//     defer lowered.deinit(allocator);
//
//     try std.testing.expectEqual(@as(u32, 0), lowered.lowered.post_check_stats.optimized_contexts);
// }

test "optimized lowering eliminates public iter adapters and mode none keeps them" {
    const allocator = std.testing.allocator;
    const source =
        \\sum_points : U64 -> U64
        \\sum_points = |extra| {
        \\    base_points = [1, 2, 3].iter()
        \\
        \\    collision_points =
        \\        if extra == 0 {
        \\            base_points
        \\        } else {
        \\            base_points.append(extra)
        \\        }
        \\
        \\    var $sum = 0
        \\    for point in collision_points {
        \\        $sum = $sum + point
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = sum_points(4)
    ;

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{});
    defer optimized.deinit(allocator);
    var ordinary = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer ordinary.deinit(allocator);

    try std.testing.expect(!try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.Iter.append"));
    // Mode `.none` inlines nothing, so the adapter stays a procedure.
    try std.testing.expect(try reachableProcDebugName(allocator, &ordinary.lowered, "Builtin.Iter.append"));
}

// Ported pending iterator redesign: this test constructs state_loop/state_continue lifted IR that the current lifted AST does not define.
// test "state loop lowers to ordinary lir joins" {
//     const allocator = std.testing.allocator;
//     const source =
//         \\main : U64
//         \\main = 0
//     ;
//
//     var lifted_source = try liftModuleAfterSpecConstr(allocator, source);
//     defer helpers.cleanupParseAndCanonical(allocator, lifted_source.resources);
//
//     const Lifted = postcheck.MonotypeLifted.Ast;
//     var lifted = lifted_source.lifted;
//     var lifted_owned = true;
//     defer if (lifted_owned) lifted.deinit();
//     lifted_source.lifted = undefined;
//
//     try std.testing.expectEqual(@as(usize, 1), lifted.roots.items.len);
//     const root_fn_id = lifted.roots.items[0].fn_id;
//     const root_fn_index = @backingInt(root_fn_id);
//     const ret_ty = lifted.fns.items[root_fn_index].ret;
//     const original_body = switch (lifted.fns.items[root_fn_index].body) {
//         .roc => |body| body,
//         .hosted => return error.TestUnexpectedResult,
//     };
//
//     const empty_params = try lifted.addTypedLocalSpan(&.{});
//     const empty_values = try lifted.addExprSpan(&.{});
//     const state_start: u32 = @intCast(lifted.state_loop_states.items.len);
//     const state0_id: Lifted.StateLoopStateId = @fromBackingInt(state_start);
//     const state1_id: Lifted.StateLoopStateId = @fromBackingInt(state_start + 1);
//
//     const break_expr = try lifted.addExpr(.{
//         .ty = ret_ty,
//         .data = .{ .break_ = original_body },
//     });
//     const continue_expr = try lifted.addExpr(.{
//         .ty = ret_ty,
//         .data = .{ .state_continue = .{
//             .target_state = state1_id,
//             .values = empty_values,
//         } },
//     });
//     const states = [_]Lifted.StateLoopState{
//         .{
//             .params = empty_params,
//             .body = continue_expr,
//         },
//         .{
//             .params = empty_params,
//             .body = break_expr,
//         },
//     };
//     const state_span = try lifted.addStateLoopStateSpan(&states);
//     const state_loop_expr = try lifted.addExpr(.{
//         .ty = ret_ty,
//         .data = .{ .state_loop = .{
//             .entry_state = state0_id,
//             .entry_values = empty_values,
//             .states = state_span,
//         } },
//     });
//     lifted.fns.items[root_fn_index].body = .{ .roc = state_loop_expr };
//
//     var solved = try postcheck.LambdaSolved.Solve.run(allocator, lifted);
//     lifted_owned = false;
//     lifted = undefined;
//     var solved_owned = true;
//     errdefer if (solved_owned) solved.deinit();
//
//     var output = try postcheck.SolvedLirLower.run(allocator, base.target.TargetUsize.native, solved, .{});
//     solved_owned = false;
//     solved = undefined;
//     defer output.deinit();
//
//     try std.testing.expectEqual(@as(usize, 1), output.lir_result.root_procs.items.len);
//     const root_proc = output.lir_result.root_procs.items[0];
//     const shape = try collectLirResultProcShape(allocator, &output.lir_result, root_proc);
//
//     try std.testing.expectEqual(@as(usize, 2), shape.join_count);
//     try std.testing.expectEqual(@as(usize, 0), shape.max_join_param_count);
//     try std.testing.expectEqual(@as(usize, 2), shape.jump_count);
// }

test "dynamic static list iter append loop splits nested callable captures" {
    const allocator = std.testing.allocator;
    const source =
        \\Point : { x : I64, y : I64 }
        \\
        \\main : U64 -> I64
        \\main = |anim_index| {
        \\    base_points = [
        \\        { x: 11, y: 2 },
        \\        { x: 13, y: 3 },
        \\        { x: 3, y: 5 },
        \\        { x: 11, y: 6 },
        \\    ].iter()
        \\
        \\    collision_points =
        \\        if anim_index == 2 {
        \\            base_points.append({ x: 2, y: 1 }).append({ x: 7, y: 1 })
        \\        } else if anim_index == 1 {
        \\            base_points.append({ x: 2, y: 2 })
        \\        } else {
        \\            base_points
        \\        }
        \\
        \\    var $sum = 0
        \\    for { x, y } in collision_points {
        \\        $sum = $sum + x + y
        \\    }
        \\    $sum
        \\}
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);
}

test "static record list iter append loop avoids direct-list append allocation" {
    const record_iter_source =
        \\Point : { x : I64, y : I64 }
        \\
        \\main : Bool -> I64
        \\main = |use_extra| {
        \\    base_points = [
        \\        { x: 11, y: 2 },
        \\    ].iter()
        \\
        \\    collision_points =
        \\        if use_extra {
        \\            base_points.append({ x: 2, y: 1 })
        \\        } else {
        \\            base_points
        \\        }
        \\
        \\    var $sum = 0
        \\    for { x, y } in collision_points {
        \\        $sum = $sum + x + y
        \\    }
        \\    $sum
        \\}
    ;
    const record_list_source =
        \\Point : { x : I64, y : I64 }
        \\
        \\main : Bool -> I64
        \\main = |use_extra| {
        \\    base_points = [
        \\        { x: 11, y: 2 },
        \\    ]
        \\
        \\    collision_points =
        \\        if use_extra {
        \\            base_points.append({ x: 2, y: 1 })
        \\        } else {
        \\            base_points
        \\        }
        \\
        \\    var $sum = 0
        \\    for { x, y } in collision_points {
        \\        $sum = $sum + x + y
        \\    }
        \\    $sum
        \\}
    ;

    try expectStaticListIterAppendLoopAvoidsListAppendAllocation(record_iter_source, record_list_source, 4);
}

test "static primitive list iter append loop avoids direct-list append allocation" {
    const primitive_iter_source =
        \\main : Bool -> I64
        \\main = |use_extra| {
        \\    base_points = [11.I64].iter()
        \\
        \\    collision_points =
        \\        if use_extra {
        \\            base_points.append(2)
        \\        } else {
        \\            base_points
        \\        }
        \\
        \\    var $sum = 0
        \\    for point in collision_points {
        \\        $sum = $sum + point
        \\    }
        \\    $sum
        \\}
    ;
    const primitive_list_source =
        \\main : Bool -> I64
        \\main = |use_extra| {
        \\    base_points = [11.I64]
        \\
        \\    collision_points =
        \\        if use_extra {
        \\            base_points.append(2)
        \\        } else {
        \\            base_points
        \\        }
        \\
        \\    var $sum = 0
        \\    for point in collision_points {
        \\        $sum = $sum + point
        \\    }
        \\    $sum
        \\}
    ;

    try expectStaticListIterAppendLoopAvoidsListAppendAllocation(primitive_iter_source, primitive_list_source, 3);
}

/// One fused pipeline for an iterator operation on one public iterator type.
/// Each pipeline also maps, so an unfused representation would have to box an
/// iterator that holds another iterator of its own type.
const SharedIteratorOperationCase = struct {
    operation: []const u8,
    owner: check.StaticDispatchRegistry.IteratorOwner,
    source: []const u8,
};

/// Operations that both `Iter` and `Stream` provide, with a pipeline per type,
/// so both types' pipelines are held to the same fused, allocation-free
/// lowering.
const shared_iterator_operation_cases = [_]SharedIteratorOperationCase{
    .{ .operation = "identity", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || List.from_iter([1.U64, 2, 3].iter().iter().map(|x| x + 1))
    },
    .{ .operation = "identity", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!([1.U64, 2, 3].iter().stream().stream().map(|x| x + 1))
    },
    .{ .operation = "keep_if", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || List.from_iter([1.U64, 2, 3].iter().keep_if(|x| x > 1).map(|x| x + 1))
    },
    .{ .operation = "keep_if", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!([1.U64, 2, 3].iter().stream().keep_if(|x| x > 1).map(|x| x + 1))
    },
    .{ .operation = "drop_if", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || List.from_iter([1.U64, 2, 3].iter().drop_if(|x| x > 1).map(|x| x + 1))
    },
    .{ .operation = "drop_if", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!([1.U64, 2, 3].iter().stream().drop_if(|x| x > 1).map(|x| x + 1))
    },
    .{ .operation = "take_first", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || List.from_iter([1.U64, 2, 3].iter().take_first(2).map(|x| x + 1))
    },
    .{ .operation = "take_first", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!([1.U64, 2, 3].iter().stream().take_first(2).map(|x| x + 1))
    },
    .{ .operation = "drop_first", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || List.from_iter([1.U64, 2, 3].iter().drop_first(1).map(|x| x + 1))
    },
    .{ .operation = "drop_first", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!([1.U64, 2, 3].iter().stream().drop_first(1).map(|x| x + 1))
    },
    .{ .operation = "with_index", .owner = .iter, .source =
    \\main : List(U64) => List((U64, U64))
    \\main = |items| List.from_iter(items.iter().map(|x| x + 1).with_index())
    },
    .{ .operation = "with_index", .owner = .stream, .source =
    \\main : List(U64) => List((U64, U64))
    \\main = |items| Stream.collect!(items.iter().stream().map(|x| x + 1).with_index())
    },

    .{ .operation = "next", .owner = .iter, .source =
    \\main : () => U64
    \\main = || {
    \\    var $rest = [1.U64, 2, 3].iter().map(|x| x + 1)
    \\    var $sum = 0.U64
    \\    while Bool.True {
    \\        match Iter.next($rest) {
    \\            Done => {
    \\                break
    \\            }
    \\            Skip({ rest }) => {
    \\                $rest = rest
    \\            }
    \\            One({ item, rest }) => {
    \\                $sum = $sum + item
    \\                $rest = rest
    \\            }
    \\        }
    \\    }
    \\    $sum
    \\}
    },
    .{ .operation = "next", .owner = .stream, .source =
    \\main : () => U64
    \\main = || {
    \\    var $rest = [1.U64, 2, 3].iter().stream().map(|x| x + 1)
    \\    var $sum = 0.U64
    \\    while Bool.True {
    \\        match Stream.next!($rest) {
    \\            Done => {
    \\                break
    \\            }
    \\            Skip({ rest }) => {
    \\                $rest = rest
    \\            }
    \\            One({ item, rest }) => {
    \\                $sum = $sum + item
    \\                $rest = rest
    \\            }
    \\        }
    \\    }
    \\    $sum
    \\}
    },
    .{ .operation = "custom", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || List.from_iter(Iter.custom(0.U64, Ok(3), |s| if s < 3 Ok((s, s + 1)) else Err(NoMore)).map(|x| x + 1))
    },
    .{ .operation = "custom", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!(Stream.custom(0.U64, Ok(3), |s| if s < 3 Ok((s, s + 1)) else Err(NoMore)).map(|x| x + 1))
    },
    .{ .operation = "map", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || List.from_iter([1.U64, 2, 3].iter().map(|x| x * 2).map(|x| x + 1))
    },
    .{ .operation = "map", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || [1.U64, 2, 3].iter().stream().map(|x| x * 2).map!(|x| x + 1).collect!()
    },
    .{ .operation = "from_iter", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!([1.U64, 2, 3].iter().stream().map(|x| x + 1))
    },
    .{ .operation = "from_iter", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!(Stream.from_iter([1.U64, 2, 3].iter()).map(|x| x + 1))
    },
    .{ .operation = "from_step", .owner = .iter, .source =
    \\main : () => List(U64)
    \\main = || List.from_iter([1.U64, 2, 3].iter().map(|x| x + 1))
    },
    .{ .operation = "from_step", .owner = .stream, .source =
    \\main : () => List(U64)
    \\main = || Stream.collect!(Stream.custom(0.U64, Err(Unknown), |s| if s < 3 Ok((s, s + 1)) else Err(NoMore)).map(|x| x + 1))
    },
};

// Repro for https://github.com/roc-lang/roc/issues/11783: a `Stream` pipeline
// must fuse exactly like its `Iter` counterpart, with no per-item boxed
// iterator state or erased step dispatch in either inline mode.
test "operations shared by Iter and Stream fuse without boxed or erased iterator state" {
    var failures: usize = 0;
    for (shared_iterator_operation_cases) |case| {
        expectSharedIteratorOperationFuses(case.source) catch |err| {
            std.debug.print("shared iterator operation {s} on .{s} did not fuse: {s}\n", .{ case.operation, @tagName(case.owner), @errorName(err) });
            failures += 1;
        };
    }
    try std.testing.expectEqual(@as(usize, 0), failures);
}

fn expectSharedIteratorOperationFuses(source: []const u8) TestError!void {
    const allocator = std.testing.allocator;
    {
        var ordinary = try lowerModuleWithOptions(allocator, source, .none, .{ .tag_reachability = true });
        defer ordinary.deinit(allocator);
        try expectLoweredIterStateHasNoBoxesOrErasedCallables(allocator, &ordinary.lowered);
    }
    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .tag_reachability = true,
    });
    defer optimized.deinit(allocator);
    try expectLoweredIterStateHasNoBoxesOrErasedCallables(allocator, &optimized.lowered);
    try std.testing.expect(!try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.Iter.next"));
    try std.testing.expect(!try reachableProcDebugName(allocator, &optimized.lowered, "Builtin.Stream.next!"));
}

test "stream from iterator collect keeps finite step callables" {
    const allocator = std.testing.allocator;
    const source =
        \\main : () => List(I64)
        \\main = || {
        \\    stream =
        \\        [1.I64, 2]
        \\            .iter()
        \\            .append(3)
        \\            .stream()
        \\            .map(|n| n + 1)
        \\
        \\    Stream.collect!(stream)
        \\}
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    try expectNoReachableErasedCallableLowering(allocator, &optimized.lowered);
}

test "optimized infinite custom iterator consumes finite prefix" {
    const source =
        \\main : U64
        \\main = {
        \\    adv : ((U64, U64) -> Try((U64, (U64, U64)), [NoMore]))
        \\    adv = |(a, b)| Try.Ok((a, (b, a + b)))
        \\
        \\    fib_iter = Iter.custom((0.U64, 1.U64), Err(Unknown), adv)
        \\
        \\    var $sum = 0.U64
        \\    for f in fib_iter.take_first(5) {
        \\        $sum = $sum + f
        \\    }
        \\    dbg $sum
        \\    $sum
        \\}
    ;

    try expectOptimizedDbgEvents(source, &.{"7"});
}

test "spec constr list filter-map loop does not produce unbound ARC locals" {
    const allocator = std.testing.allocator;
    const source =
        \\main : List(I32)
        \\main = {
        \\    var $out = []
        \\    for item in [] {
        \\        $out = $out.append(item)
        \\    }
        \\    $out
        \\}
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);
}

test "spec constr preserves known-match expect failure order" {
    try expectOptimizedHostEvents(
        \\State : { n : I64 }
        \\Step : [One({ item : I64 })]
        \\
        \\tap : I64 -> I64
        \\tap = |n| {
        \\    dbg "payload"
        \\    n
        \\}
        \\
        \\outer : State -> I64
        \\outer = |state|
        \\    match One({ item: tap(state.n) }) {
        \\        One({ item }) => {
        \\            dbg "branch-before"
        \\            expect False
        \\            item
        \\        }
        \\    }
        \\
        \\main : I64
        \\main = outer({ n: 1 })
    , .returned, &.{
        .{ .dbg = "\"payload\"" },
        .{ .dbg = "\"branch-before\"" },
        .expect_failed,
    });
}

test "spec constr preserves known-match crash order" {
    try expectOptimizedHostEvents(
        \\State : { n : I64 }
        \\Step : [One({ item : I64 })]
        \\
        \\tap : I64 -> I64
        \\tap = |n| {
        \\    dbg "payload"
        \\    n
        \\}
        \\
        \\outer : State -> I64
        \\outer = |state|
        \\    match One({ item: tap(state.n) }) {
        \\        One({ item: _ }) => {
        \\            dbg "branch-before"
        \\            crash "boom"
        \\        }
        \\    }
        \\
        \\main : I64
        \\main = outer({ n: 1 })
    , .crashed, &.{
        .{ .dbg = "\"payload\"" },
        .{ .dbg = "\"branch-before\"" },
        .{ .crashed = "boom" },
    });
}

test "spec constr specializes primitive-start record state carried by while loop" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64, acc : I64 }
        \\
        \\sum_from : I64 -> I64
        \\sum_from = |start| {
        \\    var $state = { n: start, acc: 0 }
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, acc: $state.acc + $state.n }
        \\    }
        \\
        \\    $state.acc
        \\}
        \\
        \\main : I64
        \\main = sum_from(4)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, whileRecordStateWorkerIsSpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, whileRecordStateWorkerIsGeneric));

    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateWorkerIsGeneric));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateWorkerIsScalarizedUnspecialized));
}

test "spec constr does not require single-field record wrapper for local loop splitting" {
    const allocator = std.testing.allocator;
    const wrapped_source =
        \\Start : { n : I64 }
        \\State : { n : I64, acc : I64 }
        \\
        \\sum_from : Start -> I64
        \\sum_from = |start| {
        \\    var $state = { n: start.n, acc: 0 }
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, acc: $state.acc + $state.n }
        \\    }
        \\
        \\    $state.acc
        \\}
        \\
        \\main : I64
        \\main = sum_from({ n: 4 })
    ;
    const primitive_source =
        \\State : { n : I64, acc : I64 }
        \\
        \\sum_from : I64 -> I64
        \\sum_from = |start| {
        \\    var $state = { n: start, acc: 0 }
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, acc: $state.acc + $state.n }
        \\    }
        \\
        \\    $state.acc
        \\}
        \\
        \\main : I64
        \\main = sum_from(4)
    ;

    var wrapped_optimized = try lowerModule(allocator, wrapped_source, .wrappers);
    defer wrapped_optimized.deinit(allocator);
    var primitive_optimized = try lowerModule(allocator, primitive_source, .wrappers);
    defer primitive_optimized.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &wrapped_optimized.lowered, localLoopStateIsSplitToTwoLeaves));
    try std.testing.expect(try reachableProcShape(allocator, &primitive_optimized.lowered, localLoopStateIsSplitToTwoLeaves));
}

test "spec constr splits loop record state with opaque callable field" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64, f : I64 -> I64 }
        \\
        \\inc : I64 -> I64
        \\inc = |n| n + 1
        \\
        \\sum_from : I64 -> I64
        \\sum_from = |start| {
        \\    var $state = { n: start, f: inc }
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, f: $state.f }
        \\    }
        \\
        \\    f = $state.f
        \\    f($state.n)
        \\}
        \\
        \\main : I64
        \\main = sum_from(4)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, whileRecordStateWithZeroCaptureCallableIsSpecialized));

    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateWithUnreadCallableIsScalarized));
}

test "spec constr splits loop record state with direct callable captures" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64, f : I64 -> I64 }
        \\
        \\sum_from : I64, I64, I64 -> I64
        \\sum_from = |start, scale, offset| {
        \\    f = |n| n * scale + offset
        \\    var $state = { n: start, f }
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, f: $state.f }
        \\    }
        \\
        \\    f = $state.f
        \\    f($state.n)
        \\}
        \\
        \\main : I64
        \\main = sum_from(4, 10, 3)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, whileRecordStateCarriesOnlyCounter));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateCarriesOnlyCounter));
}

test "spec constr splits loop record state with returned callable captures" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64, f : I64 -> I64 }
        \\
        \\make_affine = |scale, offset| |n| n * scale + offset
        \\
        \\sum_from : I64, I64, I64 -> I64
        \\sum_from = |start, scale, offset| {
        \\    var $state = { n: start, f: make_affine(scale, offset) }
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, f: $state.f }
        \\    }
        \\
        \\    f = $state.f
        \\    f($state.n)
        \\}
        \\
        \\main : I64
        \\main = sum_from(4, 10, 3)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, whileRecordStateCarriesOnlyCounter));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateCarriesOnlyCounter));
}

test "spec constr splits loop record state with annotated returned callable captures" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64, f : I64 -> I64 }
        \\
        \\make_affine : I64, I64 -> (I64 -> I64)
        \\make_affine = |scale, offset| |n| n * scale + offset
        \\
        \\sum_from : I64, I64, I64 -> I64
        \\sum_from = |start, scale, offset| {
        \\    var $state = { n: start, f: make_affine(scale, offset) }
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, f: $state.f }
        \\    }
        \\
        \\    f = $state.f
        \\    f($state.n)
        \\}
        \\
        \\main : I64
        \\main = sum_from(4, 10, 3)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, whileRecordStateCarriesOnlyCounter));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateCarriesOnlyCounter));
}

test "spec constr exposes direct call record result for field access" {
    const allocator = std.testing.allocator;
    const source =
        \\Start : { n : I64 }
        \\State : { n : I64, acc : I64 }
        \\
        \\make_state : I64 -> State
        \\make_state = |n| { n: n, acc: n + 1 }
        \\
        \\read_acc : Start -> I64
        \\read_acc = |start| make_state(start.n).acc
        \\
        \\main : I64
        \\main = read_acc({ n: 4 })
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "direct_call_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "struct_assign_count"));

    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, &unoptimized.lowered, "direct_call_count") > 0);
    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, &unoptimized.lowered, "struct_assign_count") > 0);
}

test "spec constr exposes block-wrapped direct call record result for field access" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64, acc : I64 }
        \\
        \\make_state : I64 -> State
        \\make_state = |n| { n: n, acc: n + 1 }
        \\
        \\main : I64
        \\main = { make_state(4) }.acc
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "direct_call_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "struct_assign_count"));

    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, &unoptimized.lowered, "direct_call_count") > 0);
    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, &unoptimized.lowered, "struct_assign_count") > 0);
}

test "spec constr exposes demanded direct call argument facts" {
    const allocator = std.testing.allocator;
    const source =
        \\State : { n : I64, acc : I64 }
        \\
        \\make_state : I64 -> State
        \\make_state = |n| { n: n, acc: n + 1 }
        \\
        \\copy_state : State -> State
        \\copy_state = |state| { n: state.n, acc: state.acc }
        \\
        \\main : I64
        \\main = copy_state(make_state(4)).acc
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "direct_call_count"));

    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, &unoptimized.lowered, "direct_call_count") > 0);
}

test "spec constr specializes if-joined record state carried by while loop" {
    const allocator = std.testing.allocator;
    const source =
        \\Start : { n : I64 }
        \\State : { n : I64, acc : I64 }
        \\
        \\sum_from : Start, Bool -> I64
        \\sum_from = |seed, flag| {
        \\    start =
        \\        if flag {
        \\            { n: seed.n, acc: 0 }
        \\        } else {
        \\            { n: seed.n - 1, acc: 1 }
        \\        }
        \\
        \\    var $state = start
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, acc: $state.acc + $state.n }
        \\    }
        \\
        \\    $state.acc
        \\}
        \\
        \\main : I64
        \\main = sum_from({ n: 4 }, True)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, branchJoinedRecordStateWorkerIsSpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, branchJoinedRecordStateWorkerIsGeneric));

    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, branchJoinedRecordStateWorkerIsGeneric));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateWorkerIsScalarizedUnspecialized));
}

test "spec constr specializes match-joined record state carried by while loop" {
    const allocator = std.testing.allocator;
    const source =
        \\Start : { n : I64 }
        \\State : { n : I64, acc : I64 }
        \\
        \\sum_from : Start, Bool -> I64
        \\sum_from = |seed, flag| {
        \\    start =
        \\        match flag {
        \\            True => { n: seed.n, acc: 0 }
        \\            False => { n: seed.n - 1, acc: 1 }
        \\        }
        \\
        \\    var $state = start
        \\
        \\    while $state.n != 0 {
        \\        $state = { n: $state.n - 1, acc: $state.acc + $state.n }
        \\    }
        \\
        \\    $state.acc
        \\}
        \\
        \\main : I64
        \\main = sum_from({ n: 4 }, True)
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var unoptimized = try lowerModule(allocator, source, .none);
    defer unoptimized.deinit(allocator);

    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, branchJoinedRecordStateWorkerIsSpecialized));
    try std.testing.expect(!try reachableProcShape(allocator, &optimized.lowered, branchJoinedRecordStateWorkerIsGeneric));

    try std.testing.expect(!try reachableProcShape(allocator, &unoptimized.lowered, branchJoinedRecordStateWorkerIsGeneric));
    try std.testing.expect(try reachableProcShape(allocator, &unoptimized.lowered, whileRecordStateWorkerIsScalarizedUnspecialized));
}

// Iterator lowering differential harness.
//
// Each `iterdiff:` test lowers ONE Roc source under two inline modes and runs
// both through the interpreter against `RuntimeHostEnv`, then asserts the two
// runs are observationally identical:
//
//   * `.wrappers` is the fully optimized/inlined lowering (the closest proxy
//     the tree has for the lower-all-known-wrappers path).
//   * `.none` runs only the bounded iterator-fusion subset used by dev builds.
//
// The two runs must agree on:
//   * crash-versus-no-crash (`RecordedRun.termination`), and
//   * the full ordered host-effect trace (`RecordedRun.events`): every `dbg`,
//     `expect` failure, and crash message, in order.
//
// Result VALUES are observed through the effect trace: each pipeline `dbg`s its
// result (and, where useful, each element as it is produced). `dbg` renders a
// value structurally and pointer-independently (e.g. `[6, 8, 10, 12]`), so a
// `dbg` of the collected List/Set output is a complete, allocation-independent
// value assertion that lives inside the compared trace. Ordered per-element
// `dbg`s additionally pin element order and effect ordering (design invariants
// 4 and 5). Allocation counts are intentionally NOT compared: fusing away
// adapter objects legitimately changes how much a run allocates.
//
// A test that fails or crashes here on the current tree is a genuine
// pre-existing divergence between the optimized and naive lowerings, not a test
// bug; such cases are committed commented-out with a `// Pre-existing
// divergence:` marker rather than weakened to pass.

fn expectRecordedRunsEqual(
    expected: eval.RuntimeHostEnv.RecordedRun,
    actual: eval.RuntimeHostEnv.RecordedRun,
) TestError!void {
    // crash-versus-no-crash
    try std.testing.expectEqual(expected.termination, actual.termination);

    // full ordered effect trace (dbg values, expect failures, crash messages)
    try std.testing.expectEqual(expected.events.len, actual.events.len);
    for (expected.events, actual.events) |expected_event, actual_event| {
        try std.testing.expectEqual(
            std.meta.activeTag(expected_event),
            std.meta.activeTag(actual_event),
        );
        switch (expected_event) {
            .effect => |expected_effect| switch (actual_event) {
                .effect => |actual_effect| try std.testing.expectEqualStrings(expected_effect.name, actual_effect.name),
                .dbg, .expect_failed, .crashed => unreachable, // the activeTag equality above proved both are effects
            },
            .dbg, .expect_failed, .crashed => {},
        }
        try std.testing.expectEqualStrings(expected_event.bytes(), actual_event.bytes());
    }
}

fn expectSameObservationsAcrossInlineModes(source: []const u8) TestError!void {
    const allocator = std.testing.allocator;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var naive = try lowerModule(allocator, source, .none);
    defer naive.deinit(allocator);

    var naive_run = try runLoweredWithHostEvents(allocator, &naive.lowered);
    defer naive_run.deinit(allocator);

    var optimized_run = try runLoweredWithHostEvents(allocator, &optimized.lowered);
    defer optimized_run.deinit(allocator);

    try expectRecordedRunsEqual(naive_run, optimized_run);
}

test "iterdiff: recursively-constructed iterator chain agrees across inline modes" {
    // The e026f6e678 fixpoint shape: `wrap` maps its iterator argument and
    // recurses on itself a runtime number of times, so the known iterator value
    // for a use site references the recursive construction and its measured
    // size saturates the work budget. Constructor specialization must not
    // deep-materialize that value; it rebinds it through a plain clone of the
    // source expression instead. This case proves that path lowers and produces
    // the same result as the naive lowering (`wrap(depth, 0..<5)` at depth 3
    // adds 3 to each element, summing to 25). `depth` is a runtime function
    // argument, so the recursion is not statically unrolled.
    try expectSameObservationsAcrossInlineModes(
        \\wrap : U64, Iter(U64) -> Iter(U64)
        \\wrap = |n, it|
        \\    if n == 0 {
        \\        it
        \\    } else {
        \\        wrap(n - 1, Iter.map(it, |x| x + 1))
        \\    }
        \\
        \\build : U64 -> U64
        \\build = |depth| {
        \\    var $sum = 0.U64
        \\    for x in wrap(depth, (0.U64..<5).iter()) {
        \\        $sum = $sum + x
        \\    }
        \\    dbg $sum
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = build(3)
    );
}

test "iterdiff: bounded list map collect agrees across inline modes" {
    // Map over a statically-known list, collected into a List, then reduced to a
    // scalar. The `dbg` of the collected list is the structural (allocation-
    // independent) value assertion; `dbg` of the scalar pins the fold result.
    try expectSameObservationsAcrossInlineModes(
        \\main : I64
        \\main = {
        \\    doubled : List(I64)
        \\    doubled =
        \\        [1.I64, 2, 3, 4, 5, 6]
        \\            .iter()
        \\            .map(|n| n * 2)
        \\            .collect()
        \\    total = List.sum(doubled)
        \\    dbg doubled
        \\    dbg total
        \\    total
        \\}
    );
}

// A filter-like adapter (`keep_if`) drives a collect loop whose loop-carried
// source iterator advances through a runtime step result. The step callable's
// successor iterator must carry the advanced inner iterator produced by the
// step, so the inner index advances every iteration and the loop terminates.
// Both lowering modes observe the same filtered list. Minimal repro:
// `[1.I64, 2, 3].iter().keep_if(|n| n > 1).collect()` returns `[2, 3]`.
test "iterdiff: bounded list map keep_if collect agrees across inline modes" {
    try expectSameObservationsAcrossInlineModes(
        \\main : I64
        \\main = {
        \\    doubled : List(I64)
        \\    doubled =
        \\        [1.I64, 2, 3, 4, 5, 6]
        \\            .iter()
        \\            .map(|n| n * 2)
        \\            .keep_if(|n| n > 5)
        \\            .collect()
        \\    total = List.sum(doubled)
        \\    dbg doubled
        \\    dbg total
        \\    total
        \\}
    );
}

test "iterdiff: if-chosen iterator chains consumed by one loop agree across inline modes" {
    try expectSameObservationsAcrossInlineModes(
        \\main : I64
        \\main = {
        \\    threshold = 4.I64
        \\    chosen : Iter(I64)
        \\    chosen =
        \\        if threshold > 3 {
        \\            [1.I64, 2, 3].iter().map(|n| n * 10)
        \\        } else {
        \\            [4.I64, 5, 6].iter().keep_if(|n| n > 4)
        \\        }
        \\    var $sum = 0.I64
        \\    for x in chosen {
        \\        dbg x
        \\        $sum = $sum + x
        \\    }
        \\    dbg $sum
        \\    $sum
        \\}
    );
}

test "iterdiff: branch-chosen append search with early return agrees across inline modes" {
    // Rocci's `on_screen_collided!` shape exactly: a zero-accumulator `for` over
    // a branch-chosen append chain of record elements that returns early on the
    // first match. The returned first-match value pins the exact pull order (base elements, then appended items in append
    // order, with the early return short-circuiting). Both lowerings must return
    // the same value for every `(selector, target)` probe.
    try expectSameObservationsAcrossInlineModes(
        \\Point : { x : I64, y : I64 }
        \\
        \\find : U64, I64 -> I64
        \\find = |selector, target| {
        \\    base = [{ x: 10, y: 1 }, { x: 20, y: 2 }, { x: 30, y: 3 }].iter()
        \\    chosen =
        \\        if selector == 2 {
        \\            base.append({ x: 40, y: 4 }).append({ x: 50, y: 5 })
        \\        } else if selector == 1 {
        \\            base.append({ x: 60, y: 6 })
        \\        } else {
        \\            base
        \\        }
        \\    for { x, y } in chosen {
        \\        if x >= target {
        \\            return x + y
        \\        }
        \\    }
        \\    -1
        \\}
        \\
        \\main : I64
        \\main = {
        \\    a = find(2, 35)
        \\    b = find(2, 45)
        \\    c = find(2, 100)
        \\    d = find(1, 55)
        \\    e = find(0, 5)
        \\    f = find(0, 100)
        \\    dbg a
        \\    dbg b
        \\    dbg c
        \\    dbg d
        \\    dbg e
        \\    dbg f
        \\    a + b + c + d + e + f
        \\}
    );
}

test "iterdiff: branch-chosen append evaluates selection and items before base-loop early return" {
    // Constructing the chosen iterator is strict: its condition and selected
    // arm's appended item run before the consuming loop. Even when the loop
    // returns from the shared base and never pulls the appended item, optimized
    // lowering must retain that exact ordered trace.
    try expectSameObservationsAcrossInlineModes(
        \\Point : { x : I64, y : I64 }
        \\
        \\trace : I64 -> I64
        \\trace = |n| {
        \\    dbg n
        \\    n
        \\}
        \\
        \\trace_point : I64, I64 -> Point
        \\trace_point = |x, y| {
        \\    dbg x
        \\    { x, y }
        \\}
        \\
        \\find : I64, I64 -> I64
        \\find = |selector, target| {
        \\    base = [{ x: 10, y: 1 }, { x: 20, y: 2 }, { x: 30, y: 3 }].iter()
        \\    chosen =
        \\        if trace(selector) == 1 {
        \\            base.append(trace_point(40, 4))
        \\        } else {
        \\            base.append(trace_point(50, 5))
        \\        }
        \\    for { x, y } in chosen {
        \\        if x >= target {
        \\            return x + y
        \\        }
        \\    }
        \\    -1
        \\}
        \\
        \\main : I64
        \\main = find(1, 5)
    );
}

test "iterdiff: set materialized mid-pipeline then iterated agrees across inline modes" {
    // Design invariant 4: constructing a Set from the elements really runs, so
    // its deduplication happens exactly where written; the pipeline then keeps
    // iterating over the materialized result. Both lowerings must observe the
    // same deduplicated element sequence and the same collected output.
    try expectSameObservationsAcrossInlineModes(
        \\main : I64
        \\main = {
        \\    deduped : Set(I64)
        \\    deduped = Set.from_list([3.I64, 1, 2, 2, 3, 1, 4, 3])
        \\    doubled : List(I64)
        \\    doubled =
        \\        deduped
        \\            .to_list()
        \\            .iter()
        \\            .map(|n| n * 2)
        \\            .collect()
        \\    dbg deduped.to_list()
        \\    dbg doubled
        \\    List.sum(doubled)
        \\}
    );
}

test "iterdiff: coarse custom is_eq set dedup keeps same representative across inline modes" {
    // Design invariant 6: the optimizer must never use a user `is_eq` result to
    // substitute one value for another. `Bucket.is_eq` compares only `key`, so
    // deduplication is a coarse quotient; `tag` is the representative-
    // distinguishing observer. Both lowerings must keep the SAME surviving
    // representative (identical ordered `tag` trace), never a different one the
    // quotient happens to call equal.
    try expectSameObservationsAcrossInlineModes(
        \\Bucket := { key : I64, tag : I64 }.{
        \\    is_eq : Bucket, Bucket -> Bool
        \\    is_eq = |a, b| a.key == b.key
        \\    to_hash : Bucket, Hasher -> Hasher
        \\    to_hash = |value, hasher| value.key.to_hash(hasher)
        \\}
        \\
        \\main : I64
        \\main = {
        \\    buckets : List(Bucket)
        \\    buckets = [
        \\        { key: 1, tag: 100 },
        \\        { key: 2, tag: 200 },
        \\        { key: 1, tag: 999 },
        \\        { key: 2, tag: 888 },
        \\        { key: 3, tag: 300 },
        \\    ]
        \\    deduped : Set(Bucket)
        \\    deduped = Set.from_list(buckets)
        \\    var $tag_sum = 0.I64
        \\    for b in deduped.to_list().iter() {
        \\        dbg b.tag
        \\        $tag_sum = $tag_sum + b.tag
        \\    }
        \\    dbg $tag_sum
        \\    $tag_sum
        \\}
    );
}

test "iterdiff: stream per-element effects agree across inline modes" {
    // Design invariant 5: a Stream pipeline's observable effect trace is the
    // per-element, innermost-first pull order, and every lowering must
    // reproduce it exactly. The `map` step `dbg`s each element as it
    // is pulled, so the ordered trace pins effect order across inline modes.
    try expectSameObservationsAcrossInlineModes(
        \\main : () => List(I64)
        \\main = || {
        \\    stream =
        \\        [1.I64, 2, 3]
        \\            .iter()
        \\            .stream()
        \\            .map(|n| {
        \\                dbg n
        \\                n * 2
        \\            })
        \\    result = Stream.collect!(stream)
        \\    dbg result
        \\    result
        \\}
    );
}

test "iterdiff: Stream.custom advance effects agree across inline modes" {
    // A custom effectful source runs its advance exactly once per pull, and
    // `map` effects interleave per element; every lowering must reproduce the
    // same ordered trace, including the final `NoMore` advance.
    try expectSameObservationsAcrossInlineModes(
        \\up_to_three! : I64 => Try((I64, I64), [NoMore])
        \\up_to_three! = |n| {
        \\    dbg n
        \\    if n < 3 { Ok((n, n + 1)) } else { Err(NoMore) }
        \\}
        \\
        \\main : () => List(I64)
        \\main = || {
        \\    stream =
        \\        Stream.custom(0.I64, Err(Unknown), up_to_three!)
        \\            .map(|n| {
        \\                dbg n * 2
        \\                n * 2
        \\            })
        \\    result = Stream.collect!(stream)
        \\    dbg result
        \\    result
        \\}
    );
}

// Pre-existing divergence: a bounded prefix (`take_first`) of an infinite custom
// iterator (`Iter.custom`, the Fibonacci unfold below) diverges between the two
// lowerings, and the seed+step representation does NOT fix it: the divergence is
// an optimizer (spec_constr) miscompile, not a representation issue. The naive
// (`.none`) run yields the correct sequence 0,1,1,2,3,5,8,13; the optimized
// (`.wrappers`) run yields 0,0,0,0,0,0,0,0 (sum 0). Root cause, confirmed from
// the lowered LIR: the custom step correctly computes the advanced `next_seed`,
// but spec_constr rebuilds the successor iterator re-reading the ORIGINAL
// captured seed instead of `next_seed` (the seed's initial value is entry-known,
// so spec_constr treats a runtime-varying loop-carried field as loop-invariant
// and freezes it). The `keep_if` hang above is the same bug on a loop-carried
// iterator box. Repro kept commented out per the iterdiff convention above; on
// the current tree, executing it sends Debug lowering down a multi-minute
// spec-constr path before it can report the disagreement.
//
// test "iterdiff: infinite custom iterator bounded prefix agrees across inline modes" {
//     try expectSameObservationsAcrossInlineModes(
//         \\main : U64
//         \\main = {
//         \\    adv : ((U64, U64) -> Try((U64, (U64, U64)), [NoMore]))
//         \\    adv = |(a, b)| Try.Ok((a, (b, a + b)))
//         \\    fib_iter = Iter.custom((0.U64, 1.U64), Err(Unknown), adv)
//         \\    var $sum = 0.U64
//         \\    for f in fib_iter.take_first(8) {
//         \\        dbg f
//         \\        $sum = $sum + f
//         \\    }
//         \\    dbg $sum
//         \\    $sum
//         \\}
//     );
// }

// Tier-one LIR identity. A bounded
// `list.iter().map(f).collect()` whose construction is statically known at its
// consuming loop fuses to the same generated-code loop as a hand-written `for`
// loop: no adapter dispatch, no per-element indirect call, one scalar loop that
// indexes the source list directly.
//
// The comparison is asserted per the principled relation rather than raw
// per-field equality across every field, because two field families cannot
// reach equality for reasons that are inherent to the compared programs, not
// missed fusion:
//
//   * Consumer allocation strategy. `.collect()` on a bounded iterator knows
//     the length up front, so it pre-sizes with `list_with_capacity` and writes
//     each element with the unchecked append. A hand-written `for` + `.append`
//     is `List.append`, which reserves incrementally (`list_reserve_for_append`)
//     and stays a per-element call. This is a consumer difference, not an
//     iterator one, so
//     `list_with_capacity`/`list_reserve_for_append`/`list_append_unsafe`/`direct_call`
//     differ by design; the relation (collect pre-sizes, manual grows) is
//     asserted instead.
//   * Adapter carried box. `map` over a list carries a nested recursive-nominal
//     iterator (map wraps the list iterator), whose loop-exit re-materialization
//     needs a box (amplified to a nested pair here). The plain list-iterator
//     `for` loop carries no such box, so its exit re-materializes nothing.
test "iterdiff: tier-one map collect matches hand-written loop shape" {
    const allocator = std.testing.allocator;
    const iter_source =
        \\main : List(I64)
        \\main =
        \\    [1.I64, 2, 3, 4, 5, 6]
        \\        .iter()
        \\        .map(|n| n * 2)
        \\        .collect()
    ;
    const loop_source =
        \\main : List(I64)
        \\main = {
        \\    var $out = []
        \\    for n in [1.I64, 2, 3, 4, 5, 6] {
        \\        $out = $out.append(n * 2)
        \\    }
        \\    $out
        \\}
    ;

    // Append promotion rewrites qualifying checked appends into slack
    // diamonds, and qualification legitimately differs between these two
    // lowerings; this test compares the fused loop skeletons themselves, so
    // it runs with promotion off.
    var iter_lowered = try lowerModuleWithOptions(allocator, iter_source, .wrappers, .{ .promote_loop_appends = false });
    defer iter_lowered.deinit(allocator);
    var loop_lowered = try lowerModuleWithOptions(allocator, loop_source, .wrappers, .{ .promote_loop_appends = false });
    defer loop_lowered.deinit(allocator);

    const iter = &iter_lowered.lowered;
    const loop = &loop_lowered.lowered;

    // Tier-one guarantee: neither side dispatches through an erased adapter
    // callable. Both the fused pipeline and the fused hand-written loop drive a
    // first-order loop with no `Iter.next` indirection.
    inline for (.{ "erased_call_count", "packed_erased_fn_count" }) |field_name| {
        try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, iter, field_name));
        try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, loop, field_name));
    }

    // Same fused loop skeleton: one loop join, the same set of back/exit edges,
    // and one direct source-list index per element on each side.
    inline for (.{ "join_count", "jump_count", "list_get_unsafe_count" }) |field_name| {
        const iter_total = try reachableProcShapeFieldTotal(allocator, iter, field_name);
        const loop_total = try reachableProcShapeFieldTotal(allocator, loop, field_name);
        try std.testing.expectEqual(loop_total, iter_total);
    }

    // Consumer allocation strategy differs by design (see header): collect
    // pre-sizes, the manual loop grows.
    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, iter, "list_with_capacity_count") >= 1);
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, loop, "list_with_capacity_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, iter, "list_reserve_for_append_count"));
    try std.testing.expect(try reachableProcShapeFieldTotal(allocator, loop, "list_reserve_for_append_count") >= 1);

    // The adapter and list loop both carry their state as scalar values, so no
    // boxed iterator state remains reachable.
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, loop, "box_box_count"));
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, iter, "box_box_count"));
}

test "iter alloc static: list append append for-loop has no boxed iterator state" {
    const allocator = std.testing.allocator;
    const source =
        \\main : U64 -> Str
        \\main = |_seed| {
        \\    base_points = [
        \\        { x: 11.I64, y: 2.I64 }, { x: 13, y: 3 },
        \\        { x: 3, y: 5 }, { x: 11, y: 6 },
        \\        { x: 9, y: 8 }, { x: 5, y: 9 },
        \\        { x: 7, y: 10 }, { x: 5, y: 12 },
        \\    ].iter()
        \\    collision_points = base_points.append({ x: 2, y: 1 }).append({ x: 7, y: 1 })
        \\    var $sum = 0.I64
        \\    for { x, y } in collision_points {
        \\        $sum = $sum + x + y
        \\    }
        \\    if $sum == 130 { "ok" } else { "bad" }
        \\}
    ;

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .tag_reachability = true });
    defer optimized.deinit(allocator);

    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "box_box_count", 0);
    try expectNoReachableErasedCallableLowering(allocator, &optimized.lowered);
}

test "iter alloc static: list append append fold has no boxed iterator state" {
    const allocator = std.testing.allocator;
    const source =
        \\main : U64 -> Str
        \\main = |_seed| {
        \\    base_points = [
        \\        { x: 11.I64, y: 2.I64 }, { x: 13, y: 3 },
        \\        { x: 3, y: 5 }, { x: 11, y: 6 },
        \\        { x: 9, y: 8 }, { x: 5, y: 9 },
        \\        { x: 7, y: 10 }, { x: 5, y: 12 },
        \\    ].iter()
        \\    collision_points = base_points.append({ x: 2, y: 1 }).append({ x: 7, y: 1 })
        \\    sum = Iter.fold(collision_points, 0.I64, |acc, p| acc + p.x + p.y)
        \\    if sum == 130 { "ok" } else { "bad" }
        \\}
    ;

    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .tag_reachability = true });
    defer optimized.deinit(allocator);

    try expectReachableProcShapeFieldEqual(allocator, &optimized.lowered, "box_box_count", 0);
    try expectNoReachableErasedCallableLowering(allocator, &optimized.lowered);
}

// Slice H aliasing guard (refcount-exactness for opportunistic mutation).
//
// Slice H turns per-element reads of a loop-carried list into borrows anchored
// on the loop join parameter, dropping the retain/release pair those reads used
// to carry. Roc's in-place mutation is refcount-exact: `List.append` mutates
// its argument in place only when the list is uniquely owned. If the elision
// ever undercounted a shared list, an append would wrongly see it as unique and
// mutate shared data. These tests alias one list into two live consumers (one
// of which would mutate it in place if it looked unique) and assert the naive
// and optimized lowerings observe identical, unmutated values.
test "iterdiff: list aliased into an append and a loop stays unmutated across inline modes" {
    // `base` feeds both an append (a would-be in-place mutation) and a loop that
    // reads it per element (the Slice H borrow pattern). Because both consumers
    // are live, `base` is shared, so the append must copy it. The per-element
    // `dbg x`, the final `dbg base`, and `dbg grown` diverge between modes if the
    // shared list is ever mutated in place.
    try expectSameObservationsAcrossInlineModes(
        \\main : I64
        \\main = {
        \\    base : List(I64)
        \\    base = [10.I64, 20, 30]
        \\    grown : List(I64)
        \\    grown = base.append(40)
        \\    var $sum = 0.I64
        \\    for x in base.iter() {
        \\        dbg x
        \\        $sum = $sum + x
        \\    }
        \\    dbg base
        \\    dbg grown
        \\    dbg $sum
        \\    $sum
        \\}
    );
}

test "iterdiff: loop-carried list appended inside its own loop stays unmutated across inline modes" {
    // The list is the loop source (carried across the join and read per element
    // as a Slice H borrow) AND is appended inside the body. It is shared for the
    // whole loop, so each append must copy it; an in-place mutation of the
    // carried source would change later iterations and the final `dbg base`.
    try expectSameObservationsAcrossInlineModes(
        \\main : U64
        \\main = {
        \\    base : List(I64)
        \\    base = [1.I64, 2, 3]
        \\    var $out = []
        \\    for x in base.iter() {
        \\        with_x : List(I64)
        \\        with_x = base.append(x)
        \\        dbg with_x
        \\        $out = $out.append(List.len(with_x))
        \\    }
        \\    dbg base
        \\    dbg $out
        \\    List.len($out)
        \\}
    );
}

test "spec constr keeps a same-binder scalar distinct from a substituted aggregate" {
    // A source pattern binder is reused across every monomorphization of its
    // binding. Here `pair` (a tuple parameter the caller passes a known tuple to,
    // so call-pattern specialization substitutes it) and `scalar` (a runtime
    // `let` local left un-inlined by a non-substitutable value) deliberately
    // share one binder at two monomorphic types. Keying binder-scoped
    // substitutions by the binder alone resolves the scalar reference to the
    // substituted tuple, materializing a tuple directly inside the result tuple.
    // The layout-carrying identity must keep them distinct.
    const allocator = std.testing.allocator;
    var mono = MonoAst.Program.init(allocator);
    var mono_consumed = false;
    errdefer if (!mono_consumed) mono.deinit();

    const shared_binder: check.CheckedBodies.BinderId = @fromBackingInt(@intCast(7));

    const u32_ty = try mono.types.add(.{ .primitive = .u32 });
    const pair_span = try mono.types.addSpan(&.{ u32_ty, u32_ty });
    const pair_ty = try mono.types.add(.{ .tuple = pair_span });
    const worker_fn_ty = try mono.types.add(.{ .func = .{
        .args = try mono.types.addSpan(&.{pair_ty}),
        .ret = pair_ty,
    } });
    const worker_fn_id = try mono.addFn(.{
        .fn_def = undefined,
        .source_fn_ty = undefined,
        .source_fn_key = .{},
        .mono_fn_ty = worker_fn_ty,
    });

    const pair_local = try mono.addLocalWithBinder(@fromBackingInt(@intCast(1)), pair_ty, shared_binder);
    const scalar_local = try mono.addLocalWithBinder(@fromBackingInt(@intCast(2)), u32_ty, shared_binder);

    const scalar_literal = try mono.addExpr(.{ .ty = u32_ty, .data = .{ .int_lit = .{ .bytes = @splat(0), .kind = .u128 } } });
    const scalar_value = try mono.addExpr(.{ .ty = u32_ty, .data = .{ .dbg = scalar_literal } });
    const scalar_pat = try mono.addPat(.{ .ty = u32_ty, .data = .{ .bind = scalar_local } });

    const pair_ref = try mono.addExpr(.{ .ty = pair_ty, .data = .{ .local = pair_local } });
    const pair_first = try mono.addExpr(.{ .ty = u32_ty, .data = .{ .tuple_access = .{ .tuple = pair_ref, .elem_index = 0 } } });
    const scalar_ref = try mono.addExpr(.{ .ty = u32_ty, .data = .{ .local = scalar_local } });
    const result_pair = try mono.addExpr(.{ .ty = pair_ty, .data = .{ .tuple = try mono.addExprSpan(&.{ pair_first, scalar_ref }) } });
    // Monotype emits operand-sequenced bodies, so the binding is a block's
    // statement (design.md "Operand Sequencing").
    const scalar_binding = try mono.addStmt(.{ .let_ = .{ .pat = scalar_pat, .value = scalar_value } });
    const worker_body = try mono.addExpr(.{ .ty = pair_ty, .data = .{ .block = .{
        .statements = try mono.addStmtSpan(&.{scalar_binding}),
        .final_expr = result_pair,
    } } });

    try mono.defs.append(allocator, .{
        .symbol = @fromBackingInt(@intCast(10)),
        .fn_id = .some(worker_fn_id),
        .args = try mono.addTypedLocalSpan(&.{.{ .local = pair_local, .ty = pair_ty }}),
        .body = .{ .roc = worker_body },
        .ret = pair_ty,
        .decl_loc = base.SourceLoc.none,
    });

    const lit_a = try mono.addExpr(.{ .ty = u32_ty, .data = .{ .int_lit = .{ .bytes = @bitCast(@as(u128, 3)), .kind = .u128 } } });
    const lit_b = try mono.addExpr(.{ .ty = u32_ty, .data = .{ .int_lit = .{ .bytes = @bitCast(@as(u128, 4)), .kind = .u128 } } });
    const call_arg = try mono.addExpr(.{ .ty = pair_ty, .data = .{ .tuple = try mono.addExprSpan(&.{ lit_a, lit_b }) } });
    const caller_body = try mono.addExpr(.{ .ty = pair_ty, .data = .{ .call_proc = .{
        .callee = MonoAst.localProcCallee(worker_fn_id),
        .args = try mono.addExprSpan(&.{call_arg}),
    } } });
    try mono.defs.append(allocator, .{
        .symbol = @fromBackingInt(@intCast(11)),
        .args = MonoAst.Span(MonoAst.TypedLocal).empty(),
        .body = .{ .roc = caller_body },
        .ret = pair_ty,
        .decl_loc = base.SourceLoc.none,
    });

    var lifted = try postcheck.MonotypeLifted.Lift.run(allocator, mono);
    mono_consumed = true;
    defer lifted.deinit();

    try postcheck.MonotypeLifted.SpecConstr.run(allocator, &lifted, .all_calls);

    // The input program has no tuple nested directly inside another tuple, so a
    // nested tuple after specialization means the substituted aggregate leaked
    // into the scalar slot.
    for (lifted.exprsView()) |expr| {
        if (std.meta.activeTag(expr.data) != .tuple) continue;
        const items = expr.data.tuple;
        const tuple_items = lifted.exprSpan(items);
        for (0..tuple_items.len) |index| {
            const item = GuardedList.at(tuple_items, index);
            if (std.meta.activeTag(lifted.getExpr(item).data) == .tuple)
                return error.SubstitutedAggregateLeakedIntoScalar;
        }
    }
}

fn bareListIterCollectLoopIsScalar(shape: ProcShape) bool {
    return shape.join_count >= 1 and
        shape.max_join_param_count >= 3 and
        shape.list_get_unsafe_count >= 1 and
        shape.list_append_unsafe_count >= 1 and
        shape.erased_call_count == 0 and
        shape.direct_call_count == 0;
}

test "bare list iter collect carries scalar list state in the loop" {
    const allocator = std.testing.allocator;
    const source =
        \\main : () -> List(I64)
        \\main = || [1.I64, 2, 3].iter().collect()
    ;
    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    // The consumer loop carries the list-iter state as scalar loop variables
    // (length payload, index) plus the output list, and indexes the source
    // list, which no pass changes, directly per element. No reachable proc dispatches through the
    // erased step callable and no per-element call remains.
    try std.testing.expect(try reachableProcShape(allocator, &optimized.lowered, bareListIterCollectLoopIsScalar));
    try std.testing.expect(!try reachableIterCollectShape(allocator, &optimized.lowered, .generic));
    try std.testing.expect(!try reachableIterCollectShape(allocator, &optimized.lowered, .specialized));
    try expectNoReachableErasedCallableLowering(allocator, &optimized.lowered);
    // The list-iter carries its step closure inline by value, so the loop state
    // needs no boxed iterator state at all; the only allocation is the output
    // list itself.
    try std.testing.expectEqual(@as(usize, 0), try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "box_box_count"));
}

test "issue 10181 explicit Str interpolation suffix checks cleanly" {
    // Repro for https://github.com/roc-lang/roc/issues/10181
    const allocator = std.testing.allocator;
    const source =
        \\main! = |_| {
        \\    x = "world"
        \\    y = "hello ${x}".Str
        \\    Ok({})
        \\}
    ;

    const resources = try helpers.parseAndCanonicalizeProgramPublishedRootsWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    try std.testing.expectEqual(@as(usize, 0), resources.checker.problems.problems.items.len);
}

const dispatch_boundary_source =
    \\Thing := [Val(Str)].{
    \\    to_str : Thing -> Str
    \\    to_str = |Thing.Val(s)| s
    \\}
    \\
    \\main : Str
    \\main = Thing.Val("hi").to_str()
;

test "dispatch evidence boundary validator accepts a published artifact" {
    const allocator = std.testing.allocator;
    var resources = try helpers.parseProgram(allocator, .module, dispatch_boundary_source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    try std.testing.expect((try resources.checked_artifact.validateDispatchEvidence()) == null);
}

// Depth pin for published evidence paths. Each level of this tuple literal
// holds its own numeral, so the function's scheme has one evidence param per
// level with paths of every length up to the nesting depth. Paths share their
// prefixes, so the published pool grows with the depth; flat per-param paths
// would total the sum of all the depths, and a literal tens of thousands of
// levels deep exhausted memory publishing its scheme.
test "deeply nested tuple literal publishes evidence paths linear in its depth" {
    const allocator = std.testing.allocator;
    const depth = 512;
    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);
    try source.appendSlice(allocator, "f = |_| ");
    for (0..depth) |_| try source.appendSlice(allocator, "(1, ");
    try source.appendSlice(allocator, "1");
    for (0..depth) |_| try source.appendSlice(allocator, ")");
    try source.appendSlice(allocator, "\n\nmain : Str\nmain = \"ok\"\n");

    var resources = try helpers.parseProgram(allocator, .module, source.items, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const templates = &resources.checked_artifact.checked_procedure_templates;
    var deepest_path: u32 = 0;
    for (templates.evidence_params_pool.items()) |param| deepest_path = @max(deepest_path, param.path.len);
    try std.testing.expect(deepest_path > depth);
    try std.testing.expect(templates.evidence_path_nodes.items().len < 4 * depth);
    try std.testing.expect((try resources.checked_artifact.validateDispatchEvidence()) == null);
}

test "literal conversion ownership includes nested codec evidence" {
    const allocator = std.testing.allocator;
    const prefix =
        \\Fmt := {}.{
        \\    parse_record_start = |_, s| Ok(Uncounted(s))
        \\    parse_record_field = |_, _, s| Ok(Done(s))
        \\    parse_record_after_field = |_, s| Ok(Continue(s))
        \\    skip_record_field = |_, s| Ok(s)
        \\}
        \\
    ;
    inline for (.{
        .{ "from_quote", "Str", "BadQuotedBytes", "\"\"" },
        .{ "from_numeral", "Numeral", "InvalidNumeral", "0" },
    }) |conversion| {
        const source = prefix ++ "\n" ++
            "Sql(row) := {}.{\n" ++
            "    " ++ conversion[0] ++ " : " ++ conversion[1] ++ " -> Try(Sql(row), [" ++ conversion[2] ++ "(Str)])\n" ++
            "        where [row.parser_for : Fmt -> ({} -> Try({ value : row, rest : {} }, _))]\n" ++
            "    " ++ conversion[0] ++ " = |_| Ok(Sql.({}))\n" ++
            "}\n" ++
            "query : Sql(row) -> [Nope, Yes(row)]\n" ++
            "query = |_| Nope\n" ++
            "run : {} -> [Nope, Yes({})]\n" ++
            "run = |_| query(" ++ conversion[3] ++ ")\n" ++
            "main = run({})\n";
        var resources = try helpers.parseProgram(
            allocator,
            .module,
            source,
            &.{},
            .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() },
        );
        defer helpers.cleanupParseAndCanonical(allocator, resources);
        const artifact = &resources.checked_artifact;
        try std.testing.expectEqual(@as(usize, 0), resources.checker.problems.problems.items.len);
        try std.testing.expect((try artifact.validateDispatchEvidence()) == null);
        var dependent_conversions: usize = 0;
        const bodies = artifact.bodies();
        for (0..bodies.nodeCount()) |raw| {
            if (bodies.index().nodeKind(@intCast(raw)) != .expr) continue;
            const expr_id: check.CheckedBodies.ExprId = @fromBackingInt(@intCast(raw));
            const raw_expr = @backingInt(expr_id);
            const plan_id, const conversion_root = switch (bodies.exprData(expr_id)) {
                .numeral => .{ bodies.numeralPlan(raw_expr) orelse continue, bodies.literalConversionRoot(raw_expr) },
                .str => if (bodies.quoteIsCustom(raw_expr)) .{ bodies.quotePlan(raw_expr) orelse continue, bodies.literalConversionRoot(raw_expr) } else continue,
                .str_segment,
                .bytes_literal,
                .lookup_local,
                .lookup_external,
                .lookup_required,
                .list,
                .empty_list,
                .tuple,
                .match_,
                .if_,
                .call,
                .record,
                .empty_record,
                .block,
                .tag,
                .nominal,
                .zero_argument_tag,
                .closure,
                .lambda,
                .binop,
                .unary_minus,
                .field_access,
                .dispatch_call,
                .interpolation,
                .structural_eq,
                .structural_hash,
                .method_eq,
                .type_dispatch_call,
                .tuple_access,
                .runtime_error,
                .crash,
                .dbg,
                .expect_err,
                .expect,
                .ellipsis,
                .anno_only,
                .break_,
                .return_,
                .for_,
                .hosted_lambda,
                .run_low_level,
                => continue,
            };
            const plan = artifact.static_dispatch_plans.plans.items()[@backingInt(plan_id)];
            try std.testing.expect(plan.resolution == .direct_parametric);
            try std.testing.expect(conversion_root == null);
            dependent_conversions += 1;
        }
        try std.testing.expectEqual(@as(usize, 1), dependent_conversions);
    }
}

test "custom literal field default gets an ordinary conversion root" {
    const allocator = std.testing.allocator;
    const source =
        \\MyNum := [Value(U64)].{
        \\    from_numeral : Numeral -> Try(MyNum, [InvalidNumeral(Str)])
        \\    from_numeral = |numeral| Ok(Value(numeral.digits_before_pt().len()))
        \\}
        \\
        \\Label := [Label(Str)].{
        \\    from_quote : Str -> Try(Label, [BadQuotedBytes(Str)])
        \\    from_quote = |str| Ok(Label(str))
        \\}
        \\
        \\Config := { size : MyNum ?? 5, label : Label ?? "hi" }
        \\
        \\config : Config
        \\config = Config.{}
        \\
        \\main = config.size
    ;

    var resources = try helpers.parseProgram(
        allocator,
        .module,
        source,
        &.{},
        .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() },
    );
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    // Per-specialization defaults have no root of their own; each default's
    // custom literal conversion is an ORDINARY conversion root in the
    // declaring module, so compile-time `Err` reporting is unchanged
    // (design.md "Defaulted Fields").
    var numeral_roots: usize = 0;
    var quote_roots: usize = 0;
    const bodies = resources.checked_artifact.bodies();
    for (bodies.defaultExprs()) |default_expr| {
        const conversion = resources.checked_artifact.compile_time_roots.root(bodies.literalConversion(default_expr).conversion_root orelse
            return error.TestUnexpectedResult);
        switch (conversion.kind) {
            .numeral_conversion => numeral_roots += 1,
            .quote_conversion => quote_roots += 1,
            .constant, .hoisted_constant, .hoisted_validation, .callable_binding, .expect, .interpolation_conversion, .repl_expr, .literal_argument => return error.TestUnexpectedResult,
        }
    }
    try std.testing.expectEqual(@as(usize, 1), numeral_roots);
    try std.testing.expectEqual(@as(usize, 1), quote_roots);

    // A root link cannot outlive its proof of independence. Pin validation
    // here as well as checking that both kinds of closed literal retain roots.
    const artifact = &resources.checked_artifact;
    try std.testing.expect((try artifact.validateDispatchEvidence()) == null);
    const plan_id = bodies.literalConversion(bodies.defaultExprs()[0]).plan orelse return error.TestUnexpectedResult;
    const plan = &artifact.static_dispatch_plans.plans.items()[@backingInt(plan_id)];
    const saved = plan.resolution;
    defer plan.resolution = saved;
    plan.resolution = .{ .direct_parametric = saved.direct_closed };
    const failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.literal_conversion_root_invalid, failure.kind);
}

test "dispatch evidence boundary validator rejects malformed specialization interface metadata" {
    const allocator = std.testing.allocator;
    const source =
        \\mk = |f| {
        \\    show = || f({}).map_err(|_| ShowFailed)
        \\    show
        \\}
        \\
        \\wrap = |f| mk(f)
        \\
        \\main : {} -> Try({}, [ShowFailed])
        \\main = |_| {
        \\    f : {} -> Try({}, [Empty])
        \\    f = |_| Ok({})
        \\    wrap(f)()
        \\}
    ;
    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const artifact = &resources.checked_artifact;
    const templates = &artifact.checked_procedure_templates;
    try std.testing.expect((try artifact.validateDispatchEvidence()) == null);
    try std.testing.expect(templates.dispatch_scopes.items().len > 0);
    try std.testing.expect(templates.specialization_interface_relations.items().len > 0);

    var template_index: ?usize = null;
    for (templates.templates.items(), 0..) |template, i| {
        if (template.specialization_interface_relations.len > 0) {
            template_index = i;
            break;
        }
    }
    const raw_template = template_index orelse return error.TestUnexpectedResult;
    const saved_template_span = templates.templates.items()[raw_template].specialization_interface_relations;
    templates.templates.items()[raw_template].specialization_interface_relations.start = @intCast(templates.specialization_interface_relations.items().len);
    templates.templates.items()[raw_template].specialization_interface_relations.len = 1;
    var failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.template_specialization_relations_out_of_bounds, failure.kind);
    templates.templates.items()[raw_template].specialization_interface_relations = saved_template_span;

    const saved_parent = templates.dispatch_scopes.items()[0].parent;
    templates.dispatch_scopes.items()[0].parent = .some(@fromBackingInt(@intCast(templates.dispatch_scopes.items().len)));
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_scope_parent_invalid, failure.kind);
    templates.dispatch_scopes.items()[0].parent = saved_parent;

    const saved_scheme_root = templates.dispatch_scopes.items()[0].scheme_root;
    templates.dispatch_scopes.items()[0].scheme_root = check.CheckedTypeIds.fromSynthesized(artifact.checked_types.payloads.items().len);
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_scope_scheme_root_out_of_bounds, failure.kind);
    templates.dispatch_scopes.items()[0].scheme_root = saved_scheme_root;

    const saved_scope = templates.specialization_interface_relations.items()[0].scope;
    templates.specialization_interface_relations.items()[0].scope = .{ .generalized = @fromBackingInt(@intCast(templates.dispatch_scopes.items().len)) };
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_relation_scope_out_of_bounds, failure.kind);
    templates.specialization_interface_relations.items()[0].scope = saved_scope;

    const saved_relation_data = templates.specialization_interface_relations.items()[0].data;
    templates.specialization_interface_relations.items()[0].data = .{ .type_equality = .{
        .left = check.CheckedTypeIds.fromSynthesized(artifact.checked_types.payloads.items().len),
        .right = templates.dispatch_scopes.items()[0].scheme_root,
    } };
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_relation_type_out_of_bounds, failure.kind);
    templates.specialization_interface_relations.items()[0].data = saved_relation_data;

    var call_index: ?usize = null;
    var direct_call_index: ?usize = null;
    var local_use_index: ?usize = null;
    for (templates.specialization_interface_relations.items(), 0..) |relation, i| switch (relation.data) {
        .call => |call| {
            if (call_index == null) call_index = i;
            if (call.direct_target != null and direct_call_index == null) direct_call_index = i;
        },
        .local_proc_use => if (local_use_index == null) {
            local_use_index = i;
        },
        .type_equality, .procedure => {},
    };

    const raw_call = call_index orelse return error.TestUnexpectedResult;
    const saved_args = templates.specialization_interface_relations.items()[raw_call].data.call.args;
    templates.specialization_interface_relations.items()[raw_call].data.call.args = .{
        .start = @intCast(templates.specialization_interface_types.items().len),
        .len = 1,
    };
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_relation_call_args_out_of_bounds, failure.kind);
    templates.specialization_interface_relations.items()[raw_call].data.call.args = saved_args;

    const raw_direct_call = direct_call_index orelse return error.TestUnexpectedResult;
    const saved_direct_target = templates.specialization_interface_relations.items()[raw_direct_call].data.call.direct_target;
    templates.specialization_interface_relations.items()[raw_direct_call].data.call.direct_target = @fromBackingInt(@intCast(artifact.resolved_value_refs.len()));
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_relation_value_ref_out_of_bounds, failure.kind);
    templates.specialization_interface_relations.items()[raw_direct_call].data.call.direct_target = saved_direct_target;

    var non_procedure_ref: ?check.CheckedArtifact.ResolvedValueRefId = null;
    for (0..artifact.resolved_value_refs.len()) |i| {
        const ref_tag = std.meta.activeTag(artifact.resolved_value_refs.ref(@fromBackingInt(@intCast(i))));
        if (ref_tag != .local_proc and
            ref_tag != .top_level_proc and
            ref_tag != .imported_proc and
            ref_tag != .hosted_proc and
            ref_tag != .platform_required_proc and
            ref_tag != .promoted_top_level_proc)
        {
            non_procedure_ref = @fromBackingInt(@intCast(i));
            break;
        }
    }
    const invalid_procedure_ref = non_procedure_ref orelse return error.TestUnexpectedResult;
    templates.specialization_interface_relations.items()[raw_direct_call].data.call.direct_target = invalid_procedure_ref;
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_relation_direct_target_invalid, failure.kind);
    templates.specialization_interface_relations.items()[raw_direct_call].data.call.direct_target = saved_direct_target;

    const raw_local_use = local_use_index orelse return error.TestUnexpectedResult;
    const saved_local_ref = templates.specialization_interface_relations.items()[raw_local_use].data.local_proc_use;
    templates.specialization_interface_relations.items()[raw_local_use].data.local_proc_use = invalid_procedure_ref;
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_relation_local_proc_use_invalid, failure.kind);
    templates.specialization_interface_relations.items()[raw_local_use].data.local_proc_use = saved_local_ref;

    const local_record = artifact.resolved_value_refs.ref(saved_local_ref).local_proc;
    const local_scope = local_record.dispatch_scope orelse return error.TestUnexpectedResult;
    const raw_local_scope = @backingInt(local_scope);
    const saved_scope_expr = templates.dispatch_scopes.items()[raw_local_scope].checked_expr;
    const next_expr = (@backingInt(saved_scope_expr) + 1) % artifact.bodies().nodeCount();
    templates.dispatch_scopes.items()[raw_local_scope].checked_expr = @fromBackingInt(@intCast(next_expr));
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.specialization_relation_local_proc_use_invalid, failure.kind);
    templates.dispatch_scopes.items()[raw_local_scope].checked_expr = saved_scope_expr;

    var path_param_span: ?@TypeOf(templates.templates.items()[0].evidence_params) = null;
    for (templates.templates.items()) |template| {
        const params = templates.evidenceParams(&template);
        for (params) |param| {
            if (param.path.len > 0) {
                path_param_span = template.evidence_params;
                break;
            }
        }
        if (path_param_span != null) break;
    }
    const saved_scope_params = templates.dispatch_scopes.items()[raw_local_scope].evidence_params;
    templates.dispatch_scopes.items()[raw_local_scope].evidence_params = path_param_span orelse return error.TestUnexpectedResult;
    failure = (try artifact.validateDispatchEvidence()) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.evidence_param_path_diverges_from_checked_type, failure.kind);
    templates.dispatch_scopes.items()[raw_local_scope].evidence_params = saved_scope_params;

    try std.testing.expect((try artifact.validateDispatchEvidence()) == null);
}

test "dispatch evidence boundary validator rejects non-normalized and malformed paths" {
    const allocator = std.testing.allocator;
    const source =
        \\helper : a -> Str where [a.to_str : a -> Str]
        \\helper = |_x| "ok"
        \\
        \\main : Str
        \\main = helper("hi")
    ;
    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const templates = &resources.checked_artifact.checked_procedure_templates;
    const paths = templates.evidence_path_nodes.items();
    try std.testing.expect(paths.len > 0);
    const original_step = paths[0].step;

    // Raw discriminant 8 is the retired checked-store `record_ext` step.
    paths[0].step.kind = 8;
    var failure = (try resources.checked_artifact.validateDispatchEvidence()) orelse
        return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.evidence_param_path_invalid_kind, failure.kind);

    // A tag label must be immediately paired with a payload-index step.
    paths[0].step.kind = 9;
    failure = (try resources.checked_artifact.validateDispatchEvidence()) orelse
        return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.evidence_param_path_invalid_shape, failure.kind);

    // A well-formed selector must still resolve over the checked callable.
    paths[0].step.kind = 0;
    paths[0].step.data = std.math.maxInt(u32);
    failure = (try resources.checked_artifact.validateDispatchEvidence()) orelse
        return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.evidence_param_path_diverges_from_checked_type, failure.kind);

    // A param's length must match the depth of the node it names.
    paths[0].step = original_step;
    try std.testing.expect((try resources.checked_artifact.validateDispatchEvidence()) == null);
    for (templates.evidence_params_pool.items()) |*param| {
        if (param.path.len != 0) param.path.len += 1;
    }
    failure = (try resources.checked_artifact.validateDispatchEvidence()) orelse
        return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.evidence_param_path_out_of_bounds, failure.kind);
}

test "dispatch evidence boundary validator reports a removed dispatch plan by node" {
    const allocator = std.testing.allocator;
    var resources = try helpers.parseProgram(allocator, .module, dispatch_boundary_source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const table = &resources.checked_artifact.static_dispatch_plans;
    const bodies = resources.checked_artifact.bodies();
    const removed: usize = for (table.by_node.items(), 0..) |entry, i| {
        if (bodies.index().nodeKind(entry.key) != .expr) continue;
        if (bodies.exprData(@fromBackingInt(@intCast(entry.key))) == .dispatch_call) break i;
    } else return error.TestUnexpectedResult;
    const removed_node = table.by_node.items()[removed].key;

    const original_by_node = table.by_node;
    const original_items = original_by_node.items();
    const without_removed = try allocator.alloc(check.StaticDispatchRegistry.PlanKV, original_items.len - 1);
    defer allocator.free(without_removed);
    @memcpy(without_removed[0..removed], original_items[0..removed]);
    @memcpy(without_removed[removed..], original_items[removed + 1 ..]);
    table.by_node = .fromBorrowedSlice(without_removed);
    defer table.by_node = original_by_node;

    const failure = (try resources.checked_artifact.validateDispatchEvidence()) orelse
        return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.dispatch_expr_missing_plan, failure.kind);
    try std.testing.expectEqual(removed_node, failure.node.?);
}

test "dispatch evidence boundary validator names the method of a dangling evidence node" {
    const allocator = std.testing.allocator;
    var resources = try helpers.parseProgram(allocator, .module, dispatch_boundary_source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const table = &resources.checked_artifact.static_dispatch_plans;
    var corrupted_method: ?[]const u8 = null;
    for (table.plans.items()) |*plan| {
        switch (plan.resolution) {
            .direct_closed => {
                plan.resolution = .{ .direct_closed = .{ .evidence = @fromBackingInt(@intCast(table.evidence_nodes.items().len)) } };
                corrupted_method = resources.checked_artifact.canonical_names.methodNameText(plan.method);
                break;
            },
            .direct_parametric => {
                plan.resolution = .{ .direct_parametric = .{ .evidence = @fromBackingInt(@intCast(table.evidence_nodes.items().len)) } };
                corrupted_method = resources.checked_artifact.canonical_names.methodNameText(plan.method);
                break;
            },
            .direct_pending,
            .evidence_dependent,
            .structural,
            .checked_error,
            .@"unreachable",
            => {},
        }
    }
    try std.testing.expect(corrupted_method != null);

    const failure = (try resources.checked_artifact.validateDispatchEvidence()) orelse
        return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.plan_evidence_node_out_of_bounds, failure.kind);
    const named_method = resources.checked_artifact.canonical_names.methodNameText(failure.method orelse return error.TestUnexpectedResult);
    try std.testing.expectEqualStrings(corrupted_method.?, named_method);
}

test "dispatch evidence boundary validator reports a site-evidence key outside the module's nodes" {
    const allocator = std.testing.allocator;
    // A where-constrained helper instantiated at a concrete type gives the
    // instantiation site a site-evidence entry to corrupt.
    const source =
        \\Thing := [Val(Str)].{
        \\    to_str : Thing -> Str
        \\    to_str = |Thing.Val(s)| s
        \\}
        \\
        \\helper : a -> Str where [a.to_str : a -> Str]
        \\helper = |x| x.to_str()
        \\
        \\main : Str
        \\main = helper(Thing.Val("hi"))
    ;
    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    const table = &resources.checked_artifact.static_dispatch_plans;
    try std.testing.expect(table.site_evidence.items().len > 0);
    table.site_evidence.items()[0].key = @intCast(resources.checked_artifact.bodies().nodeCount());

    const failure = (try resources.checked_artifact.validateDispatchEvidence()) orelse
        return error.TestUnexpectedResult;
    try std.testing.expectEqual(check.CheckedArtifact.DispatchEvidenceFailure.Kind.site_evidence_key_out_of_bounds, failure.kind);
    try std.testing.expectEqual(@as(?u32, 0), failure.index);
}

test "compiler-generated dispatch classes lower via checked evidence" {
    const allocator = std.testing.allocator;
    // One program exercising every compiler-generated dispatch class served
    // by the component-lookup seam: iterator `for` dispatch, structural
    // record equality dispatching a nominal component's own `is_eq`,
    // `Str.inspect` through a custom `to_inspect`, and parser-format
    // synthesis with builtin Set helpers (JSON parse of a Set field).
    // Debug-mode lowering asserts dispatch-evidence totality by invariant
    // throughout, and the evaluated output asserts every class resolved to
    // the RIGHT target, not merely some lowerable one.
    const source =
        \\Speed := [Mph(U64)].{
        \\    is_eq : Speed, Speed -> Bool
        \\    is_eq = |Speed.Mph(a), Speed.Mph(b)| a == b
        \\    to_inspect : Speed -> Str
        \\    to_inspect = |Speed.Mph(mph)| Str.inspect(mph)
        \\}
        \\
        \\main : Bool
        \\main = {
        \\    var $sum = 0.U64
        \\    for item in [1.U64, 2.U64, 3.U64] {
        \\        $sum = $sum + item
        \\    }
        \\    lhs = { speed: Speed.Mph($sum), label: "total" }
        \\    rhs = { speed: Speed.Mph(6), label: "total" }
        \\    other = { speed: Speed.Mph(7), label: "total" }
        \\    parsed : Try({ names : Set(Str) }, [InvalidJson(Str)])
        \\    parsed = Json.parse("{ \"names\": [\"a\", \"b\"] }")
        \\    parsed_count = match parsed {
        \\        Ok(rec) => rec.names.len()
        \\        Err(_) => 0
        \\    }
        \\    lhs == rhs and lhs != other and parsed_count == 2 and Str.inspect(lhs.speed) == "6"
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(allocator, std.testing.io, .module, source, &.{}, .native, try sharedPrePublishedBuiltin(), null, .lss);
    defer compiled.deinit(allocator);

    // The program must check cleanly: a reported problem would resolve the
    // dispatch plans as checked errors and crash-lower the very classes this
    // test exists to exercise.
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);

    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("True", output);
}

test "W6a open where-method widening and nested evidence lower through explicit per-use provenance" {
    const allocator = std.testing.allocator;
    const source =
        \\describe_wide : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe_wide = |x| x.status()
        \\
        \\Job := [Pending, Failed].{
        \\    status : Job -> [Ok(Str), Err(Str)]
        \\    status = |job| match job { Pending => Ok("p"), Failed => Err("f") }
        \\}
        \\
        \\load : a -> Try(Str, [NotFound, Other]) where [a.fetch : a -> Try(Str, [NotFound])]
        \\load = |x| {
        \\    value = x.fetch()?
        \\    Ok(value)
        \\}
        \\
        \\Src := [S].{
        \\    fetch : Src -> Try(Str, [NotFound])
        \\    fetch = |_| Ok("hit")
        \\}
        \\
        \\both : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\both = |x| {
        \\    first = match x.status() { Ok(s) => s, Err(e) => e }
        \\    if Str.is_empty(first) Extra else x.status()
        \\}
        \\
        \\Named := [N].{
        \\    name : Named -> Str
        \\    name = |_| "named"
        \\}
        \\
        \\Nested(a) := [Wrap(a)].{
        \\    status : Nested(a) -> [Ok(Str), Err(Str)] where [a.name : a -> Str]
        \\    status = |Nested.Wrap(inner)| Ok(inner.name())
        \\}
        \\
        \\nested_wide : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\nested_wide = |x| x.status()
        \\
        \\nested_closed : a -> Str where [a.status : a -> [Ok(Str), Err(Str)]]
        \\nested_closed = |x| match x.status() { Ok(s) => s, Err(e) => e }
        \\
        \\Subset := [Only].{
        \\    status : Subset -> [Ok(Str)]
        \\    status = |_| Ok("subset")
        \\}
        \\
        \\subset_closed : a -> Str where [a.status : a -> [Ok(Str), Err(Str)]]
        \\subset_closed = |x| match x.status() { Ok(s) => s, Err(e) => e }
        \\
        \\Mid := [M].{
        \\    name : Mid -> Str
        \\    name = |_| "mid"
        \\}
        \\
        \\Source := [SourceValue].{
        \\    step : Source -> Mid
        \\    step = |_| Mid.M
        \\}
        \\
        \\RequiresRecord(a) := [R(a)].{
        \\    plus : RequiresRecord(a), RequiresRecord(a) -> RequiresRecord(a)
        \\        where [a.step : a -> b, b.name : b -> Str]
        \\    plus = |left, _| match left {
        \\        R(inner) => {
        \\            stepped = inner.step()
        \\            _ = stepped.name()
        \\            left
        \\        }
        \\    }
        \\}
        \\
        \\repeat_plus : a, U64 -> a where [a.plus : a, a -> a]
        \\repeat_plus = |x, n|
        \\    if n == 0 { x.plus(x) } else { repeat_plus(x, n - 1) }
        \\
        \\main : Bool
        \\main = {
        \\    pending_ok = match describe_wide(Job.Pending) { Ok(s) => s == "p", Err(_) => False, Extra => False }
        \\    failed_ok = match describe_wide(Job.Failed) { Ok(_) => False, Err(s) => s == "f", Extra => False }
        \\    question_ok = match load(Src.S) { Ok(s) => s == "hit", Err(_) => False }
        \\    both_ok = match both(Job.Pending) { Ok(s) => s == "p", Err(_) => False, Extra => False }
        \\    nested = Nested.Wrap(Named.N)
        \\    nested_wide_ok = match nested_wide(nested) { Ok(s) => s == "named", Err(_) => False, Extra => False }
        \\    nested_closed_ok = nested_closed(nested) == "named"
        \\    subset_ok = subset_closed(Subset.Only) == "subset"
        \\    required = repeat_plus(RequiresRecord.R(Source.SourceValue), 1)
        \\    required_ok = match required { RequiresRecord.R(Source.SourceValue) => True }
        \\    pending_ok and failed_ok and question_ok and both_ok and nested_wide_ok and nested_closed_ok and subset_ok and required_ok
        \\}
    ;

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);

    // `RequiresRecord.plus` has constraint-callable-only nested evidence,
    // so its target cannot be rebuilt from the independent callable. The raw
    // where-use complete map must preserve the enclosing slot's resolved
    // nested vector through checked-artifact construction and Monotype lowering.
    var found_requires_record_reuse = false;
    for (compiled.resources.checked_artifact.static_dispatch_plans.plans.items()) |plan| {
        if (!std.mem.eql(
            u8,
            compiled.resources.checked_artifact.canonical_names.methodNameText(plan.method),
            "plus",
        )) continue;
        switch (plan.resolution) {
            .evidence_dependent => |dependent| {
                if (dependent.independent_callable and dependent.reuse_slot_nested_evidence) {
                    found_requires_record_reuse = true;
                }
            },
            .direct_pending,
            .direct_closed,
            .direct_parametric,
            .structural,
            .checked_error,
            .@"unreachable",
            => {},
        }
    }
    try std.testing.expect(found_requires_record_reuse);

    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("True", output);
}

/// Monotype functions the lowering generated rather than specialized from a
/// Roc definition: an unavailable hosted declaration's stand-in and a
/// field-names iterator step. A plain Roc module that requests a closed
/// implementation at a wider row has none: the implementation is specialized
/// at its declared row and its result row joins the request's (design.md "Row
/// Joins"), so this count is the mechanism witness that no generated
/// conversion stands between them.
fn checkedGeneratedFnCount(program: *const MonoAst.Program) usize {
    var count: usize = 0;
    for (program.view().fns) |function| {
        switch (function.source.fn_def) {
            .checked_generated => count += 1,
            .local_template,
            .imported_template,
            .nested,
            .local_hosted,
            .imported_hosted,
            .parser_runtime,
            .encoder_for_runtime,
            => {},
        }
    }
    return count;
}

test "W6b widened closed where-method impl is specialized once with no generated function" {
    const allocator = std.testing.allocator;
    // `status` is published at the closed row `[Ok(Str), Err(Str)]` while
    // `describe` requests `[Ok(Str), Err(Str), Extra]`. The impl's row widens
    // to the request's and the impl is specialized there (design.md "Closed
    // Result Rows At Template Boundaries"); nothing is generated to convert
    // between them. Running the program proves only the answer, so the
    // generated-function count is the witness.
    const widened =
        \\describe : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe = |x| x.status()
        \\
        \\Job := [Pending([Ok(Str), Err(Str)])].{
        \\    status : Job -> [Ok(Str), Err(Str)]
        \\    status = |job| match job { Pending(result) => result }
        \\}
        \\
        \\show : [Ok(Str), Err(Str), Extra] -> Str
        \\show = |v| match v { Ok(s) => "Ok(${s})", Err(e) => "Err(${e})", Extra => "Extra" }
        \\
        \\expect show(describe(Job.Pending(Ok("cv")))) == "Ok(cv)"
        \\
        \\main = 0
    ;
    var widened_lowered = try lowerMonotypeModuleWithOptions(allocator, widened, .{
        .root_selection = .test_expects,
    });
    defer widened_lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&widened_lowered.mono));

    // The control: the same dispatch requested at the impl's own row.
    const exact =
        \\describe : a -> [Ok(Str), Err(Str)] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe = |x| x.status()
        \\
        \\Job := [Pending([Ok(Str), Err(Str)])].{
        \\    status : Job -> [Ok(Str), Err(Str)]
        \\    status = |job| match job { Pending(result) => result }
        \\}
        \\
        \\show : [Ok(Str), Err(Str)] -> Str
        \\show = |v| match v { Ok(s) => "Ok(${s})", Err(e) => "Err(${e})" }
        \\
        \\expect show(describe(Job.Pending(Ok("cv")))) == "Ok(cv)"
        \\
        \\main = 0
    ;
    var exact_lowered = try lowerMonotypeModuleWithOptions(allocator, exact, .{
        .root_selection = .test_expects,
    });
    defer exact_lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&exact_lowered.mono));
}

test "issue 11626: a shared callee's closed result row is specialized per caller row" {
    const allocator = std.testing.allocator;
    // `respond`'s result row is closed and both pages call it at `Str`, but
    // each page's result flows into its own `Try` error row. Each call is
    // requested at its page's row, so `respond` is specialized once per row
    // and the two rows never meet (design.md "Closed Result Rows At Template
    // Boundaries"): `main`'s stored type lists `NotFound(Str)` and
    // `NotFound(U64)` in two rows, not one.
    const source = @import("issue_11626_source.zig").source ++
        \\
        \\main = (text_page(""), number_page(""), text_page("ok"), number_page("ok"))
        \\
    ;
    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings(
        "(Err(NotFound(\"owned error payload longer than an inline string\")), Err(NotFound(7)), Ok(\"text\"), Ok(\"number\"))",
        output,
    );
}

test "issue 12625: a construction forwarding a parameter crosses its composed result's return boundary" {
    const allocator = std.testing.allocator;
    // The body `Err(tag)` builds its own `Try`, but its error row is the
    // parameter's, which the `?` result widens with `Early`. The parameter
    // read keeps its own row and the body crosses the return boundary
    // (design.md "Closed Result Rows At Template Boundaries").
    const source =
        \\check = |ok| if ok Ok({}) else Err(Early)
        \\fail = |ok, tag| {
        \\    _x = check(ok)?
        \\    Err(tag)
        \\}
        \\
        \\main = (fail(Bool.True, Missing), fail(Bool.False, Missing), fail(Bool.True, Named("owned payload longer than an inline string")))
        \\
    ;
    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings(
        "(Err(Missing), Err(Early), Err(Named(\"owned payload longer than an inline string\")))",
        output,
    );
}

test "issue 12625: a construction forwarding a closed parameter widens like its constructing twin" {
    const allocator = std.testing.allocator;
    // Each forwarder's payload is its closed parameter's row; its constructing
    // twin builds the same payload itself. Identical signatures are used
    // identically (design.md "Row Subsumption"), so both are called at a
    // wider row.
    const source =
        \\fwd_err : [A] -> Try(Str, [A])
        \\fwd_err = |x| Err(x)
        \\
        \\con_err : [A] -> Try(Str, [A])
        \\con_err = |x| match x {
        \\    A => Err(A)
        \\}
        \\
        \\fwd_ok : [A] -> Try([A], Str)
        \\fwd_ok = |x| Ok(x)
        \\
        \\fwd_wrap : [A] -> [W([A])]
        \\fwd_wrap = |x| W(x)
        \\
        \\err_name : Try(Str, [A, B]) -> Str
        \\err_name = |t| match t {
        \\    Ok(s) => s
        \\    Err(A) => "err a"
        \\    Err(B) => "err b"
        \\}
        \\
        \\ok_name : Try([A, B], Str) -> Str
        \\ok_name = |t| match t {
        \\    Ok(A) => "ok a"
        \\    Ok(B) => "ok b"
        \\    Err(s) => s
        \\}
        \\
        \\wrap_name : [W([A, B])] -> Str
        \\wrap_name = |w| match w {
        \\    W(A) => "w a"
        \\    W(B) => "w b"
        \\}
        \\
        \\main = (err_name(fwd_err(A)), err_name(con_err(A)), ok_name(fwd_ok(A)), wrap_name(fwd_wrap(A)))
        \\
    ;
    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("(\"err a\", \"err a\", \"ok a\", \"w a\")", output);
}

test "issue 11626: a closed-row callee gets one specialization per widened caller row" {
    const allocator = std.testing.allocator;
    const source =
        \\respond = |text| Ok(text)
        \\text_page = |text| if text == "" Err(NotFound("owned error payload longer than an inline string")) else respond("text")
        \\number_page = |text| if text == "" Err(NotFound(7.U64)) else respond("number")
        \\same_page = |text| if text == "" Err(NotFound(8.U64)) else respond("same")
        \\
        \\main : Bool
        \\main = {
        \\    text_ok = text_page("ok") == Ok("text")
        \\    number_ok = number_page("ok") == Ok("number")
        \\    same_ok = same_page("ok") == Ok("same")
        \\    text_ok and number_ok and same_ok
        \\}
    ;
    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("True", output);

    // `number_page` and `same_page` request the same row, so they share.
    var lowered_source = try lowerModuleWithProcDebugNames(allocator, source, .none);
    defer lowered_source.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 2), countProcsNamed(&lowered_source.lowered.lir_result.store, "respond"));
}

test "W6b question-widened closed Try impl needs no generated function" {
    const allocator = std.testing.allocator;
    // The `Try` instance of the same mechanism: `fetch` publishes the closed
    // error row `[NotFound]` and `?` requests `[NotFound, Other]`; the two
    // error rows join, and nothing unwraps or re-wraps the `Try`.
    const source =
        \\load : a -> Try(Str, [NotFound, Other]) where [a.fetch : a -> Try(Str, [NotFound])]
        \\load = |x| {
        \\    s = x.fetch()?
        \\    Ok(s)
        \\}
        \\
        \\Src := [S(Try(Str, [NotFound]))].{
        \\    fetch : Src -> Try(Str, [NotFound])
        \\    fetch = |src| match src { S(result) => result }
        \\}
        \\
        \\expect match load(Src.S(Ok("hit"))) { Ok(s) => s == "hit", Err(_) => False }
        \\
        \\main = 0
    ;
    var lowered = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .root_selection = .test_expects,
    });
    defer lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&lowered.mono));
}

test "W6b closed impl reached through nested evidence needs no generated function" {
    const allocator = std.testing.allocator;
    // `Wrap.status` carries its OWN where-clause, so the obligation that
    // reaches it drags a second requirement along, and its published result
    // row is still closed by `closed_ok` / `closed_err`. `describe` uses the
    // method twice in one body—exhaustively at the declared row and widened—so
    // one declared-row specialization serves both uses and its result row
    // joins the wider one. `test/cli`'s `WidenNestedEvidenceClosedImpl.roc`
    // runs this program on both backends and only proves it computes the
    // right answer; the generated-function count is what proves the
    // mechanism.
    const source =
        \\Wrap(a) := [W(a, [Ok(Str), Err(Str)], [Ok(Str), Err(Str)])].{
        \\    status : Wrap(a) -> [Ok(Str), Err(Str)] where [a.name : a -> Str]
        \\    status = |w| match w { W(inner, if_thing, otherwise) => if inner.name() == "thing" if_thing else otherwise }
        \\}
        \\
        \\Thing := [T].{
        \\    name : Thing -> Str
        \\    name = |_| "thing"
        \\}
        \\
        \\Other := [O].{
        \\    name : Other -> Str
        \\    name = |_| "other"
        \\}
        \\
        \\describe : x -> [Ok(Str), Err(Str), Extra] where [x.status : x -> [Ok(Str), Err(Str)]]
        \\describe = |x| {
        \\    first = match x.status() {
        \\        Ok(s) => s
        \\        Err(e) => e
        \\    }
        \\    if first == "" Extra else x.status()
        \\}
        \\
        \\show : [Ok(Str), Err(Str), Extra] -> Str
        \\show = |v| match v { Ok(s) => "Ok(${s})", Err(e) => "Err(${e})", Extra => "Extra" }
        \\
        \\expect show(describe(Wrap.W(Thing.T, Ok("ok"), Err("err")))) == "Ok(ok)"
        \\expect show(describe(Wrap.W(Other.O, Ok("ok"), Err("err")))) == "Err(err)"
        \\
        \\main = 0
    ;
    var lowered = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .root_selection = .test_expects,
    });
    defer lowered.deinit(allocator);
    // `Wrap(Thing)` and `Wrap(Other)` are distinct specializations of
    // `status`; neither needs a generated function.
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&lowered.mono));
}

test "W6b closed impl with rigid payloads is specialized at the requested payloads" {
    const allocator = std.testing.allocator;
    // `Relay(a).route` publishes the closed row `[Ok(a), Err(a)]`—closed
    // because it returns its own input-position parameter—with RIGID
    // payloads. `lowerCheckedTypeVariable` seals a rigid to the empty tag
    // union, so the request relation takes a payload's representation from
    // the REQUEST rather than from `lowerType` of the checked root (design.md
    // "Closed Result Rows At Template Boundaries"). Both constructors carry a
    // payload, so one taken from the declared type would be a zero-sized
    // representation rather than a `Str`.
    const source =
        \\Relay(a) := [R(a)].{
        \\    route : Relay(a), [Ok(a), Err(a)] -> [Ok(a), Err(a)]
        \\    route = |_, v| v
        \\}
        \\
        \\describe : r, [Ok(Str), Err(Str)] -> [Ok(Str), Err(Str), Extra] where [r.route : r, [Ok(Str), Err(Str)] -> [Ok(Str), Err(Str)]]
        \\describe = |x, v| x.route(v)
        \\
        \\show : [Ok(Str), Err(Str), Extra] -> Str
        \\show = |v| match v { Ok(s) => "Ok(${s})", Err(e) => "Err(${e})", Extra => "Extra" }
        \\
        \\expect show(describe(Relay.R("seed"), Ok("arg"))) == "Ok(arg)"
        \\expect show(describe(Relay.R("seed"), Err("bad"))) == "Err(bad)"
        \\
        \\main = 0
    ;
    var lowered = try lowerMonotypeModuleWithOptions(allocator, source, .{
        .root_selection = .test_expects,
    });
    defer lowered.deinit(allocator);
    // Both expects request `Relay(Str).route` at the same widened type; no
    // function is generated for it.
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&lowered.mono));
}

test "W6b direct-result row join numbers the impl's result at the requested row at run time" {
    const allocator = std.testing.allocator;
    // The executing half of "W6b widened closed where-method impl ...", which
    // only lowers. `Extra` is chosen because it SORTS BETWEEN the declared
    // labels: tags are ordered by name, so the declared row alone numbers
    // `Err` 0, `Ok` 1 while the joined row numbers `Err` 0, `Extra` 1,
    // `Ok` 2. The impl's result and `describe`'s result are one row (design.md
    // "Row Joins"), so the impl constructs `Ok` at 2; a lowering that
    // numbered the impl's result by its declared row alone would read the
    // `Ok` payload out of a payload-less `Extra`—which only running the
    // program can catch. (`Err` is 0 in both numberings and proves nothing on
    // its own; it is here so both constructors travel through the join.)
    const source =
        \\Job := [Run([Ok(Str), Err(Str)])].{
        \\    status : Job -> [Ok(Str), Err(Str)]
        \\    status = |job| match job { Run(result) => result }
        \\}
        \\
        \\describe : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe = |x| x.status()
        \\
        \\show : [Ok(Str), Err(Str), Extra] -> Str
        \\show = |v| match v { Ok(s) => "Ok(${s})", Err(e) => "Err(${e})", Extra => "Extra" }
        \\
        \\main : Bool
        \\main = {
        \\    pending_ok = show(describe(Job.Run(Ok("ok")))) == "Ok(ok)"
        \\    failed_ok = show(describe(Job.Run(Err("bad")))) == "Err(bad)"
        \\    pending_ok and failed_ok
        \\}
    ;

    // The mechanism witness: no generated function stands between the impl
    // and the request, so the join is what produces the value below.
    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&lowered.mono));

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);

    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("True", output);
}

test "W6b Try error-row join numbers the impl's error at the requested row at run time" {
    const allocator = std.testing.allocator;
    // The `Try` instance, executed. The extra label is `Gone` rather than the
    // `Other` the lowering-only test uses, because `Other` sorts AFTER
    // `NotFound` and leaves it at discriminant 0 in both rows—a wrong
    // numbering would still produce the right answer. `Gone` sorts first, so
    // the declared row alone numbers `NotFound` 0 while the joined row numbers
    // `Gone` 0 and `NotFound` 1, and an impl numbered by its declared row
    // alone would report `Gone` where it returned `NotFound`.
    const source =
        \\Src := [Load(Try(Str, [NotFound]))].{
        \\    fetch : Src -> Try(Str, [NotFound])
        \\    fetch = |src| match src { Load(result) => result }
        \\}
        \\
        \\load : a -> Try(Str, [Gone, NotFound]) where [a.fetch : a -> Try(Str, [NotFound])]
        \\load = |x| {
        \\    s = x.fetch()?
        \\    Ok(s)
        \\}
        \\
        \\show : Try(Str, [Gone, NotFound]) -> Str
        \\show = |v| match v { Ok(s) => "Ok(${s})", Err(Gone) => "Gone", Err(NotFound) => "NotFound" }
        \\
        \\main : Bool
        \\main = {
        \\    found_ok = show(load(Src.Load(Ok("hit")))) == "Ok(hit)"
        \\    missing_ok = show(load(Src.Load(Err(NotFound)))) == "NotFound"
        \\    found_ok and missing_ok
        \\}
    ;

    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&lowered.mono));

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);

    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("True", output);
}

test "W6b alias-wrapped closed Try error row joins the requested row at run time" {
    const allocator = std.testing.allocator;
    // The declared `Try` reached through a transparent alias. The checked side
    // crosses alias layers when it widens the `?`'s closed row, and the join
    // descends through the alias to the `Try`'s error argument on the mono
    // side too. `test/cli/WidenAliasTryClosedImpl.roc` runs the same shape end
    // to end on both backends; the count below pins that no generated
    // function serves the request.
    //
    // `Gone` sorts before `NotFound`, so the declared row alone numbers
    // `NotFound` 0 while the joined row numbers `Gone` 0 and `NotFound` 1: an
    // impl numbered by its declared row alone would report `Gone` where it
    // returned `NotFound`.
    const source =
        \\IoResult(a) : Try(a, [NotFound])
        \\
        \\Src := [Load(IoResult(Str))].{
        \\    fetch : Src -> IoResult(Str)
        \\    fetch = |src| match src { Load(result) => result }
        \\}
        \\
        \\load : a -> Try(Str, [Gone, NotFound]) where [a.fetch : a -> IoResult(Str)]
        \\load = |x| {
        \\    s = x.fetch()?
        \\    Ok(s)
        \\}
        \\
        \\show : Try(Str, [Gone, NotFound]) -> Str
        \\show = |v| match v { Ok(s) => "Ok(${s})", Err(Gone) => "Gone", Err(NotFound) => "NotFound" }
        \\
        \\main : Bool
        \\main = {
        \\    found_ok = show(load(Src.Load(Ok("hit")))) == "Ok(hit)"
        \\    missing_ok = show(load(Src.Load(Err(NotFound)))) == "NotFound"
        \\    found_ok and missing_ok
        \\}
    ;

    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&lowered.mono));

    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .lss,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);

    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("True", output);
}

test "polarity W3 open-method widening generates nothing" {
    const allocator = std.testing.allocator;
    // `test/cli/OpenMethodWidenedCaller.roc` and `OpenMethodOwnRowCaller.roc`
    // are mechanism-blind: they assert exit status, the pass line and the
    // absence of panic needles, so they pass whatever representation the rows
    // take. These counts pin that nothing is generated for them.
    const widened =
        \\Rows := {}.{
        \\    wrapped : Rows -> Try(Str, [Unavailable])
        \\    wrapped = |_| Ok("x")
        \\}
        \\
        \\wrap : Rows -> Try(Str, [Unavailable])
        \\wrap = |rows| rows.wrapped()
        \\
        \\use : Rows -> Try(Str, [Unavailable, Other])
        \\use = |rows| {
        \\    s = wrap(rows)?
        \\    Ok(s)
        \\}
        \\
        \\expect use(Rows.{}) == Ok("x")
        \\
        \\main = 0
    ;
    var widened_lowered = try lowerMonotypeModuleWithOptions(allocator, widened, .{
        .root_selection = .test_expects,
    });
    defer widened_lowered.deinit(allocator);

    // `OpenMethodOwnRowCaller.roc`: the same program with nothing widened.
    const own_row =
        \\Rows := {}.{
        \\    wrapped : Rows -> Try(Str, [Unavailable])
        \\    wrapped = |_| Ok("x")
        \\}
        \\
        \\wrap : Rows -> Try(Str, [Unavailable])
        \\wrap = |rows| rows.wrapped()
        \\
        \\use : Rows -> Try(Str, [Unavailable])
        \\use = |rows| {
        \\    s = wrap(rows)?
        \\    Ok(s)
        \\}
        \\
        \\expect use(Rows.{}) == Ok("x")
        \\
        \\main = 0
    ;
    var own_row_lowered = try lowerMonotypeModuleWithOptions(allocator, own_row, .{
        .root_selection = .test_expects,
    });
    defer own_row_lowered.deinit(allocator);

    // The widened program without the intermediate `wrap`: `?` widens the
    // method's own published row directly.
    const direct =
        \\Rows := {}.{
        \\    wrapped : Rows -> Try(Str, [Unavailable])
        \\    wrapped = |_| Ok("x")
        \\}
        \\
        \\use : Rows -> Try(Str, [Unavailable, Other])
        \\use = |rows| {
        \\    s = rows.wrapped()?
        \\    Ok(s)
        \\}
        \\
        \\expect use(Rows.{}) == Ok("x")
        \\
        \\main = 0
    ;
    var direct_lowered = try lowerMonotypeModuleWithOptions(allocator, direct, .{
        .root_selection = .test_expects,
    });
    defer direct_lowered.deinit(allocator);

    // No generated function in any of the three. Every row `?` widens here
    // belongs to an ORDINARY ANNOTATED signature—`wrap`'s in the first
    // program, the method `wrapped`'s own in the third—and an ordinary
    // annotated result row is implicitly open: its extension is an unresolved
    // flex the request relation unifies with the wider row like any other, so
    // each specialization lowers at the row it was requested at. A closed
    // published row (the `W6b ...` tests above) is specialized at its own row
    // and joins the request's (design.md "Row Joins"); neither case generates
    // a function.
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&widened_lowered.mono));
    // Nothing is requested wider than it was published.
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&own_row_lowered.mono));
    try std.testing.expectEqual(@as(usize, 0), checkedGeneratedFnCount(&direct_lowered.mono));
}

// Repro for https://github.com/roc-lang/roc/issues/10301: a list produced by an
// opaque effectful expression and iterated by `for` must scalarize into a raw
// indexed loop in the root proc, leaving no per-element iterator-step calls in
// any reachable proc.
test "issue 10301 for-loop over effect-produced list scalarizes" {
    const allocator = std.testing.allocator;
    const source =
        \\produce : U64 -> List(U64)
        \\produce = |n| {
        \\    dbg "produce"
        \\    [n, 2, 3]
        \\}
        \\
        \\main : U64
        \\main = {
        \\    var $sum = 0
        \\    for byte in produce(1) {
        \\        $sum = $sum * 31 + byte
        \\    }
        \\    $sum
        \\}
    ;
    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    const root_shape = try collectProcShape(allocator, &optimized.lowered, try rootProc(&optimized.lowered));
    const reachable_total = try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_get_unsafe_count");
    // Every raw list access lives in the root: the iterator scalarized into a
    // direct indexed loop, and no per-element step proc remains reachable.
    try std.testing.expect(root_shape.list_get_unsafe_count >= 1);
    try std.testing.expectEqual(root_shape.list_get_unsafe_count, reachable_total);
}

test "iter alloc static: runtime list for-loop has no boxed iterator state" {
    const allocator = std.testing.allocator;
    const source =
        \\main : List(U8) -> U64
        \\main = |bytes| {
        \\    var $sum = 0.U64
        \\    for byte in bytes {
        \\        $sum = $sum + byte.to_u64()
        \\    }
        \\    $sum
        \\}
    ;
    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{ .tag_reachability = true });
    defer lowered.deinit(allocator);

    try expectLoweredIterStateHasNoBoxesOrErasedCallables(allocator, &lowered.lowered);
}

// Repro for https://github.com/roc-lang/roc/issues/10340: the fold must
// scalarize into one self-contained raw-indexed loop in the root proc, without
// peeling the first step and calling a separate fused worker for the rest. The
// exact-single-use plan also inlines the effectful list producer.
test "issue 10340 fold over effect-produced list scalarizes in root" {
    const allocator = std.testing.allocator;
    const source =
        \\produce : U64 -> List(U64)
        \\produce = |n| {
        \\    dbg 7.U64
        \\    [n, 2, 3]
        \\}
        \\
        \\main : U64
        \\main = Iter.fold(produce(1).iter(), 0, |acc, byte| acc * 31 + byte)
    ;
    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    const root_shape = try collectProcShape(allocator, &optimized.lowered, try rootProc(&optimized.lowered));
    const reachable_total = try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_get_unsafe_count");
    try std.testing.expect(root_shape.list_get_unsafe_count >= 1);
    try std.testing.expect(root_shape.join_count >= 1);
    // The producer and every indexed read are in the root, so no producer or
    // peeled-loop worker call remains.
    try std.testing.expectEqual(@as(usize, 0), root_shape.direct_call_count);
    try std.testing.expectEqual(root_shape.list_get_unsafe_count, reachable_total);

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &optimized.lowered.lir_result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &optimized.lowered.lir_result.store,
        &optimized.lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();
    const result = try interpreter.eval(.{ .proc_id = try rootProc(&optimized.lowered) });
    switch (result) {
        .value => |value| try std.testing.expectEqual(@as(u64, 1026), value.read(u64)),
    }
}

// Repro for https://github.com/roc-lang/roc/issues/10317: a loop-carried
// variable reassigned under a branch must keep resolving through its binder
// identity after the carried slot is rebound to a fresh param; a dangling
// reference would surface as a phantom root argument.
test "issue 10317 loop-carried reassignment keeps root arg count" {
    const allocator = std.testing.allocator;
    const source =
        \\main : I64
        \\main = {
        \\    var $x = 0
        \\    var $y = 0
        \\    for flag in [Bool.False] {
        \\        $y = if flag {
        \\            $x = 1
        \\            0
        \\        } else {
        \\            0
        \\        }
        \\    }
        \\    $x + $y
        \\}
    ;
    var dev = try lowerModule(allocator, source, .none);
    defer dev.deinit(allocator);
    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    // Comparing full argument layouts (not just counts) rules out a phantom
    // argument replacing a legitimate one at the same arity.
    const dev_layouts = try mainProcArgLayouts(allocator, &dev.lowered);
    defer allocator.free(dev_layouts);
    const opt_layouts = try mainProcArgLayouts(allocator, &optimized.lowered);
    defer allocator.free(opt_layouts);
    try std.testing.expectEqualSlices(LayoutIdx, dev_layouts, opt_layouts);
}

test "iterdiff: issue 10317 branch-reassigned carry agrees across inline modes" {
    try expectSameObservationsAcrossInlineModes(
        \\main : I64
        \\main = {
        \\    var $x = 0
        \\    var $y = 0
        \\    for flag in [Bool.False, Bool.True, Bool.False] {
        \\        $y = if flag {
        \\            $x = $x + 1
        \\            $x
        \\        } else {
        \\            $y
        \\        }
        \\    }
        \\    dbg $x
        \\    dbg $y
        \\    $x * 10 + $y
        \\}
    );
}

test "iterdiff: match-reassigned carry agrees across inline modes" {
    try expectSameObservationsAcrossInlineModes(
        \\main : I64
        \\main = {
        \\    var $x = 0
        \\    var $y = 0
        \\    for v in [1.I64, 0, 2, 0] {
        \\        $y = match v {
        \\            0 => $y
        \\            n => {
        \\                $x = $x + n
        \\                $x
        \\            }
        \\        }
        \\    }
        \\    dbg $x
        \\    dbg $y
        \\    $x * 10 + $y
        \\}
    );
}

test "sequential effect-produced for-loops both scalarize" {
    const allocator = std.testing.allocator;
    const source =
        \\produce : U64 -> List(U64)
        \\produce = |n| {
        \\    dbg 7
        \\    [n, 2, 3]
        \\}
        \\
        \\main : U64
        \\main = {
        \\    var $a = 0.U64
        \\    for x in produce(1) {
        \\        $a = $a + x
        \\    }
        \\    var $b = 0.U64
        \\    for y in produce(4) {
        \\        $b = $b * 2 + y
        \\    }
        \\    $a + $b
        \\}
    ;
    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    const root_shape = try collectProcShape(allocator, &optimized.lowered, try rootProc(&optimized.lowered));
    const reachable_total = try reachableProcShapeFieldTotal(allocator, &optimized.lowered, "list_get_unsafe_count");
    // Both loops fuse: each contributes its raw indexed access in the root and
    // no step proc remains reachable for either.
    try std.testing.expect(root_shape.list_get_unsafe_count >= 2);
    try std.testing.expectEqual(root_shape.list_get_unsafe_count, reachable_total);
}

test "issue 10301 producer effect runs exactly once when the loop fuses" {
    try expectOptimizedDbgEvents(
        \\produce : U64 -> List(U64)
        \\produce = |n| {
        \\    dbg 7.U64
        \\    [n, 2, 3]
        \\}
        \\
        \\main : {}
        \\main = {
        \\    var $sum = 0.U64
        \\    for byte in produce(1) {
        \\        $sum = $sum * 31 + byte
        \\    }
        \\    dbg $sum
        \\    {}
        \\}
    ,
        &.{ "7", "1026" },
    );
}

test "iterdiff: effect-produced fold agrees across inline modes" {
    try expectSameObservationsAcrossInlineModes(
        \\produce : U64 -> List(U64)
        \\produce = |n| {
        \\    dbg 7.U64
        \\    [n, 2, 3]
        \\}
        \\
        \\main : U64
        \\main = {
        \\    total = Iter.fold(produce(1).iter(), 0, |acc, byte| acc * 31 + byte)
        \\    dbg total
        \\    total
        \\}
    );
}

test "iterdiff: effect-produced for-loop agrees across inline modes" {
    try expectSameObservationsAcrossInlineModes(
        \\produce : U64 -> List(U64)
        \\produce = |n| {
        \\    dbg 7
        \\    [n, 2, 3]
        \\}
        \\
        \\main : U64
        \\main = {
        \\    var $sum = 0.U64
        \\    for byte in produce(1) {
        \\        dbg byte
        \\        $sum = $sum * 31 + byte
        \\    }
        \\    dbg $sum
        \\    $sum
        \\}
    );
}

test "iterdiff: two effect producers keep source order across inline modes" {
    try expectSameObservationsAcrossInlineModes(
        \\produce : U64, U64 -> List(U64)
        \\produce = |label, n| {
        \\    dbg label
        \\    [n, 2, 3]
        \\}
        \\
        \\combine : List(U64), List(U64) -> U64
        \\combine = |xs, ys| {
        \\    var $sum = 0.U64
        \\    for x in xs {
        \\        $sum = $sum + x
        \\    }
        \\    for y in ys {
        \\        $sum = $sum * 2 + y
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = combine(produce(1, 10), produce(2, 20))
    );
}

test "iterdiff: conditional effect producer stays conditional across inline modes" {
    try expectSameObservationsAcrossInlineModes(
        \\produce : U64 -> List(U64)
        \\produce = |n| {
        \\    dbg n
        \\    [n, 2, 3]
        \\}
        \\
        \\pick : Bool -> U64
        \\pick = |flag| {
        \\    xs = if flag { produce(1) } else { [] }
        \\    var $sum = 0.U64
        \\    for x in xs {
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
        \\
        \\main : U64
        \\main = pick(Bool.True) + pick(Bool.False)
    );
}

// Repro for https://github.com/roc-lang/roc/issues/10253: the recursive call
// must carry the current position, 1, into the next iteration's `prev_len`.
test "issue 10253 optimized tail recursion preserves the previous scalar argument" {
    try expectOptimizedDbgEvents(
        \\go : U64, List(U64), U64, Bool -> U64
        \\go = |pos, heads, prev_len, _pending| {
        \\    heads2 = heads.set(0, 7) ?? []
        \\    cur = if pos != 0 { pos } else { 0 }
        \\    if prev_len != 0 {
        \\        prev_len
        \\    } else {
        \\        go(pos + 1, heads2, cur, Bool.False)
        \\    }
        \\}
        \\
        \\main : U64 -> {}
        \\main = |zero| {
        \\    dbg go(zero + 1, [], 0, Bool.False)
        \\    {}
        \\}
    ,
        &.{"1"},
    );
}

/// How many distinct fields of `record` are read before the first call in the
/// proc, and how many are read overall. A record update evaluates its own
/// field expressions as calls; spread-carried fields are read out of the base
/// before those run, so an update that carries any spread field reads more
/// than one field ahead of its first call. Leaving a spread read after a call
/// keeps the base live across whatever that call does to a collection read out
/// of it, which is what forces the copy path in issue 10426.
fn recordFieldReadCounts(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    proc_id: LIR.LirProcSpecId,
    record: LIR.LocalId,
) TestError!struct { before_first_call: usize, total: usize } {
    const store = &lowered.lir_result.store;
    const proc = store.getProcSpec(proc_id);
    const body = proc.body.get() orelse return .{ .before_first_call = 0, .total = 0 };

    var aliases = collections.DenseMap(LIR.LocalId, void).init(allocator);
    defer aliases.deinit();
    try aliases.put(record, {});

    var before = std.AutoHashMap(u32, void).init(allocator);
    defer before.deinit();
    var total = std.AutoHashMap(u32, void).init(allocator);
    defer total.deinit();

    // Straight-line walk from the entry: the reads in question are all in the
    // proc's entry chain, and stopping at the first branch keeps the count
    // unambiguous.
    var cursor = body;
    var seen_call = false;
    var steps: usize = 0;
    while (steps < 4096) : (steps += 1) {
        switch (store.getCFStmtImmediate(cursor).*) {
            .assign_ref => |stmt| {
                switch (stmt.op.kind) {
                    .local => if (aliases.contains(stmt.op.source)) try aliases.put(stmt.target, {}),
                    .field => if (aliases.contains(stmt.op.source)) {
                        try total.put(stmt.op.index, {});
                        if (!seen_call) try before.put(stmt.op.index, {});
                    },
                    .discriminant,
                    .tag_payload,
                    .tag_payload_struct,
                    .list_reinterpret,
                    .nominal,
                    => {},
                }
                cursor = stmt.next;
            },
            inline .assign_call => |stmt| {
                seen_call = true;
                cursor = stmt.next;
            },
            .assign_low_level => |stmt| {
                seen_call = true;
                cursor = stmt.next;
            },
            inline .assign_literal, .init_uninitialized, .assign_call_erased, .assign_packed_erased_fn, .dyn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .incref, .decref, .decref_if_initialized, .free => |stmt| {
                cursor = stmt.next;
            },
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => break,
        }
    }
    return .{ .before_first_call = before.count(), .total = total.count() };
}

// Issue 10426: with several refcounted fields, a record update wrote in place
// only for the field whose read happened to come last -- canonical field
// order, so whichever sorted last, and nothing at all when a non-refcounted
// field sorted after them. Every other field copied its whole collection.
// Spread-carried reads now bind before the update's own field expressions, so
// the base's last use precedes the mutation for every field.
test "issue 10426 record update reads spread fields before the mutation" {
    const allocator = std.testing.allocator;
    const source =
        \\Model : { count : I64, other : List(I64), rows : List(I64) }
        \\
        \\bump_other : Model -> Model
        \\bump_other = |m| { ..m, count: m.count + 1, other: List.set(m.other, 0, 7) ?? [] }
        \\
        \\bump_rows : Model -> Model
        \\bump_rows = |m| { ..m, count: m.count + 1, rows: List.set(m.rows, 0, 7) ?? [] }
        \\
        \\main : I64
        \\main = {
        \\    m0 = { count: 0, other: List.repeat(1, 8), rows: List.repeat(2, 8) }
        \\    a = bump_rows(bump_other(m0))
        \\    a.count + (List.get(a.other, 0) ?? 0) + (List.get(a.rows, 0) ?? 0)
        \\}
    ;

    var lowered = try lowerModule(allocator, source, .none);
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var checked_any = false;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const proc = store.getProcSpec(proc_id);
        const args = store.getLocalSpan(proc.args);
        if (GuardedList.borrowLen(args) != 1) continue;
        const counts = try recordFieldReadCounts(allocator, &lowered.lowered, proc_id, GuardedList.at(args, 0));
        // The update procs read the spread field and `count` in their entry
        // chain, before the branch the mutated field's expression builds;
        // anything reading fewer than two fields is unrelated.
        if (counts.total < 2) continue;
        checked_any = true;
        // Both the spread field and the explicit `count` read precede the
        // first call; only the mutated field's read may follow it.
        try std.testing.expect(counts.before_first_call >= 2);
    }
    try std.testing.expect(checked_any);
}

// Counts incref statements whose value is the target of a `ref.field` read
// (or a pure alias of one) anywhere in the proc. Field takes hand such reads
// the container's stored unit, so a take-covered read pays no retain.
fn fieldReadRetainCount(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    proc_id: LIR.LirProcSpecId,
) TestError!usize {
    const store = &lowered.lir_result.store;
    const proc = store.getProcSpec(proc_id);
    const body = proc.body.get() orelse return 0;

    var read_targets = collections.DenseMap(LIR.LocalId, void).init(allocator);
    defer read_targets.deinit();
    var retained = collections.DenseMap(LIR.LocalId, void).init(allocator);
    defer retained.deinit();
    var visited = std.AutoHashMap(u32, void).init(allocator);
    defer visited.deinit();
    var stack = std.ArrayList(LIR.CFStmtId).empty;
    defer stack.deinit(allocator);

    // Two sweeps so alias edges and increfs seen before their read resolve:
    // first collect read targets and their alias closure, then count.
    for (0..2) |sweep| {
        visited.clearRetainingCapacity();
        stack.clearRetainingCapacity();
        try stack.append(allocator, body);
        while (stack.pop()) |cursor| {
            const seen = try visited.getOrPut(@backingInt(cursor));
            if (seen.found_existing) continue;
            switch (store.getCFStmtImmediate(cursor).*) {
                .assign_ref => |stmt| {
                    switch (stmt.op.kind) {
                        .field => try read_targets.put(stmt.target, {}),
                        .local => if (read_targets.contains(stmt.op.source)) {
                            try read_targets.put(stmt.target, {});
                        },
                        .discriminant,
                        .tag_payload,
                        .tag_payload_struct,
                        .list_reinterpret,
                        .nominal,
                        => {},
                    }
                    try stack.append(allocator, stmt.next);
                },
                .incref => |stmt| {
                    if (sweep == 1 and read_targets.contains(stmt.value)) {
                        try retained.put(stmt.value, {});
                    }
                    try stack.append(allocator, stmt.next);
                },
                inline .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .dyn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .decref, .decref_if_initialized, .free => |stmt| {
                    try stack.append(allocator, stmt.next);
                },
                .switch_stmt => |stmt| {
                    const branches = store.getCFSwitchBranches(stmt.branches);
                    for (0..GuardedList.borrowLen(branches)) |i| {
                        try stack.append(allocator, GuardedList.at(branches, i).body);
                    }
                    try stack.append(allocator, stmt.default_branch);
                    if (stmt.continuation) |continuation| try stack.append(allocator, continuation);
                },
                .switch_initialized_payload => |stmt| {
                    try stack.append(allocator, stmt.initialized_branch);
                    try stack.append(allocator, stmt.uninitialized_branch);
                },
                .str_match => |stmt| {
                    try stack.append(allocator, stmt.on_match);
                    try stack.append(allocator, stmt.on_miss);
                },
                .str_match_set => |stmt| {
                    const arms = store.getStrMatchArms(stmt.arms);
                    for (0..GuardedList.borrowLen(arms)) |i| {
                        try stack.append(allocator, GuardedList.at(arms, i).on_match);
                    }
                    try stack.append(allocator, stmt.on_miss);
                },
                .join => |stmt| {
                    try stack.append(allocator, stmt.body);
                    try stack.append(allocator, stmt.remainder);
                },
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .jump,
                .ret,
                .crash,
                => {},
            }
        }
    }
    return retained.count();
}

// A locally built record whose fields are read once each and then dies is
// dismantled by field takes: every read on the record's spine keeps the
// record's stored unit instead of paying a retain, so the update's mutation
// sees a unique collection and writes in place. Both records here qualify,
// leaving no retained field read anywhere in the program.
test "field takes drop the field-read retains of dying local records" {
    const allocator = std.testing.allocator;
    const source =
        \\main : I64
        \\main = {
        \\    m = { count: 0.I64, other: List.repeat(1.I64, 8), rows: List.repeat(2.I64, 8) }
        \\    a = { ..m, count: m.count + 1, rows: List.set(m.rows, 0, 7) ?? [] }
        \\    a.count + (List.get(a.other, 0) ?? 0) + (List.get(a.rows, 0) ?? 0)
        \\}
    ;

    var lowered = try lowerModule(allocator, source, .none);
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var root_retained: ?usize = null;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const proc = store.getProcSpec(proc_id);
        const args = store.getLocalSpan(proc.args);
        if (GuardedList.borrowLen(args) != 0) continue;
        if (proc.body == .none) continue;
        const retained = try fieldReadRetainCount(allocator, &lowered.lowered, proc_id);
        root_retained = (root_retained orelse 0) + retained;
    }
    // m's `count`/`other`/`rows` reads and a's `count`/`other` reads are all
    // takes; only a's `rows` read may retain.
    try std.testing.expect(root_retained != null);
    try std.testing.expectEqual(@as(usize, 0), root_retained.?);
}

// A field read placed after an if-diamond still takes: every branch of the
// lowered switch falls straight through to its shared continuation, so the
// read past the rejoin runs exactly once on every path and may consume the
// dying record's stored unit for its field. Because this record has one RC
// field, its root ownership resource ends at the take; checked-call failure
// restitution must restore the standalone field carrier, not manufacture a
// residual aggregate resource after the diamond.
test "field takes cross a fall-through branch diamond" {
    const allocator = std.testing.allocator;
    const source =
        \\main : I64
        \\main = {
        \\    m = { flag: 3.I64, rows: List.repeat(2.I64, 8) }
        \\    bump = if m.flag > 0 { 1.I64 } else { 2 }
        \\    r = List.set(m.rows, 0, bump) ?? []
        \\    (List.get(r, 0) ?? 0) + bump
        \\}
    ;

    var lowered = try lowerModule(allocator, source, .none);
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var root_retained: ?usize = null;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const proc = store.getProcSpec(proc_id);
        const args = store.getLocalSpan(proc.args);
        if (GuardedList.borrowLen(args) != 0) continue;
        if (proc.body == .none) continue;
        const retained = try fieldReadRetainCount(allocator, &lowered.lowered, proc_id);
        root_retained = (root_retained orelse 0) + retained;
    }
    try std.testing.expect(root_retained != null);
    try std.testing.expectEqual(@as(usize, 0), root_retained.?);
}

// A field consumed on every arm of a branch—here List.set's success arm and
// the `??` fallback arm—takes on each path: the paths are exclusive, each
// takes exactly once, and the residual is the same wherever the record dies.
// The one-RC-field projection is also ownership-complete, so this pins that
// one call position receives the root-unit receipt only—not a second partial
// field receipt—and that the failure arm can move the restored unit onward.
test "field takes split across the arms of a branch" {
    const allocator = std.testing.allocator;
    const source =
        \\main : I64
        \\main = {
        \\    m = { rows: List.repeat(2.I64, 8), n: 3.I64 }
        \\    r = List.set(m.rows, 9, 7) ?? m.rows
        \\    (List.get(r, 0) ?? 0) + m.n
        \\}
    ;

    var lowered = try lowerModule(allocator, source, .wrappers);
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var root_retained: ?usize = null;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const proc = store.getProcSpec(proc_id);
        const args = store.getLocalSpan(proc.args);
        if (GuardedList.borrowLen(args) != 0) continue;
        if (proc.body == .none) continue;
        const retained = try fieldReadRetainCount(allocator, &lowered.lowered, proc_id);
        root_retained = (root_retained orelse 0) + retained;
    }
    try std.testing.expect(root_retained != null);
    try std.testing.expectEqual(@as(usize, 0), root_retained.?);
}

// Repro for https://github.com/roc-lang/roc/issues/12009
//
// `step` can only ever return `Ok`, so tag reachability removes the caller's
// discriminant switch and leaves an unguarded `Ok` payload read of the call
// result. That payload view still owns every refcounted byte of the dying
// `Try`, so its record's field reads must take the union's stored units
// rather than each paying a retain followed by a whole release of the `Try`
// on every loop iteration.
/// The field reads of `main` that bind a struct or a tag union, and how many
/// of each are takes.
const MainFieldReadTakes = struct {
    struct_takes: usize = 0,
    tag_union_reads: usize = 0,
    tag_union_takes: usize = 0,
};

fn mainFieldReadTakes(allocator: Allocator, lowered: *const lir.CheckedPipeline.LoweredProgram) TestError!MainFieldReadTakes {
    const store = &lowered.lir_result.store;
    const layouts = &lowered.lir_result.layouts;
    var counts: MainFieldReadTakes = .{};
    var found_main = false;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (!std.mem.eql(u8, name, "main")) continue;
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        found_main = true;
        const stmts = try procStmts(allocator, store, proc_id);
        defer allocator.free(stmts);
        for (stmts) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .assign_ref or stmt.assign_ref.op.kind != .field) continue;
            // Residual field releases inserted by ARC dismantle (such as early
            // field-death releases of unread fields) are not source field reads.
            if (store.stmtOriginKind(stmt_id).isArcInserted()) continue;
            const taken = store.stmtRowOrDefault(stmt.assign_ref.extra).take_kind == .take;
            const tag = layouts.getLayout(store.getLocal(stmt.assign_ref.target).layout_idx).tag;
            if (tag == .struct_) counts.struct_takes += @intFromBool(taken);
            if (tag == .tag_union) {
                counts.tag_union_reads += 1;
                counts.tag_union_takes += @intFromBool(taken);
            }
        }
    }
    if (!found_main) return error.MissingRootProcedure;
    return counts;
}

/// The retains of field-read bindings (and their aliases) across every `main`
/// procedure.
fn mainFieldReadRetainCount(allocator: Allocator, lowered: *const lir.CheckedPipeline.LoweredProgram) TestError!usize {
    const store = &lowered.lir_result.store;
    var retained: usize = 0;
    var found_main = false;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (!std.mem.eql(u8, name, "main")) continue;
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        found_main = true;
        retained += try fieldReadRetainCount(allocator, lowered, proc_id);
    }
    if (!found_main) return error.MissingRootProcedure;
    return retained;
}

/// A dying record whose `view` field is a record with one refcounted field,
/// read by functions that take ownership in their mandatory owned variants.
const dying_view_record_source =
    \\Tree := [Node(List(Tree)), Leaf(List(Str))]
    \\
    \\consume : Tree -> List(Str)
    \\consume = |tree| match tree {
    \\    Leaf(items) => items
    \\    Node(kids) => {
    \\        var $out = []
    \\        for kid in kids {
    \\            $out = $out.concat(consume(kid))
    \\        }
    \\        $out
    \\    }
    \\}
    \\
    \\find : Tree, Str -> Try(Str, [Missing])
    \\find = |tree, name| match tree {
    \\    Leaf(items) => items.find_first(|s| s == name).map_err(|_| Missing)
    \\    Node(kids) => match kids.first() {
    \\        Ok(kid) => find(kid, name)
    \\        Err(_) => Err(Missing)
    \\    }
    \\}
    \\
    \\View : { indexed : Bool, first : Tree }
    \\
    \\lookup_first : View, Str -> Try(Str, [Missing])
    \\lookup_first = |view, name| {
    \\    if !view.indexed {
    \\        return Err(Missing)
    \\    }
    \\    find(view.first, name)
    \\}
    \\
    \\indexed : Str -> { view : View, cache : Str }
    \\indexed = |s| {
    \\    items = ["a${s}", "b${s}"]
    \\    { view: { indexed: True, first: Node([Leaf(items)]) }, cache: "c${s}" }
    \\}
    \\
;

// https://github.com/roc-lang/roc/issues/12436
//
// `view` reaches `lookup_first`'s owned variant after its `first` field was
// passed to `consume`. The view is taken out of the dying record whole and
// holds its own slots, so `first` is read from it without a take: the later
// `lookup_first` call still reads it.
test "field takes: a view taken whole keeps a field it is read again for" {
    const allocator = std.testing.allocator;
    const source = dying_view_record_source ++
        \\main : Str -> Bool
        \\main = |s| {
        \\    view = indexed(s).view
        \\    a = consume(view.first) == ["a", "b"]
        \\    b = lookup_first(view, "a") == Ok("a")
        \\    a and b
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer lowered.deinit(allocator);

    const counts = try mainFieldReadTakes(allocator, &lowered.lowered);
    try std.testing.expectEqual(@as(usize, 1), counts.struct_takes);
    try std.testing.expectEqual(@as(usize, 1), counts.tag_union_reads);
    try std.testing.expectEqual(@as(usize, 0), counts.tag_union_takes);
}

// With the calls in the other order, `view` is taken whole and lent to
// `lookup_first`, and then `first` is taken out of the view for `consume`.
// The read of `first` comes after the view's last whole use, so the read
// takes the field out of its slot, and nothing in `main` retains a field
// read.
test "field takes: a view taken whole gives up a field after its last whole use" {
    const allocator = std.testing.allocator;
    const source = dying_view_record_source ++
        \\main : Str -> Bool
        \\main = |s| {
        \\    view = indexed(s).view
        \\    b = lookup_first(view, "a") == Ok("a")
        \\    a = consume(view.first) == ["a", "b"]
        \\    a and b
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer lowered.deinit(allocator);

    const counts = try mainFieldReadTakes(allocator, &lowered.lowered);
    try std.testing.expectEqual(@as(usize, 1), counts.struct_takes);
    try std.testing.expectEqual(@as(usize, 1), counts.tag_union_reads);
    try std.testing.expectEqual(@as(usize, 1), counts.tag_union_takes);
    try std.testing.expectEqual(@as(usize, 0), try mainFieldReadRetainCount(allocator, &lowered.lowered));
}

// A field read twice: the first read's binding reaches `consume` after the
// second read did. The first read is no take, so it borrows the record's
// stored field at that later call, and the second read may not take it.
test "field takes: a borrowed read used after a second read of its field blocks that read's take" {
    const allocator = std.testing.allocator;
    const source = dying_view_record_source ++
        \\pair : Str -> { a : Tree, b : Str }
        \\pair = |s| {
        \\    items = ["a${s}", "b${s}"]
        \\    { a: Node([Leaf(items)]), b: "c${s}" }
        \\}
        \\
        \\main : Str -> Bool
        \\main = |s| {
        \\    r = pair(s)
        \\    t = r.a
        \\    x = consume(r.a)
        \\    y = consume(t)
        \\    x == y
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer lowered.deinit(allocator);

    const counts = try mainFieldReadTakes(allocator, &lowered.lowered);
    try std.testing.expectEqual(@as(usize, 2), counts.tag_union_reads);
    try std.testing.expectEqual(@as(usize, 0), counts.tag_union_takes);
}

/// A record whose first two fields are tag unions wrapping two lists each,
/// and a function that takes ownership of a list.
const record_of_wrapped_lists_source =
    \\Wrapped : [Wrapped({ xs : List(U64), ys : List(U64) }), Missing]
    \\
    \\State : { first : Wrapped, second : Wrapped, writes : U64 }
    \\
    \\make : U64 -> State
    \\make = |n| {
    \\    first: Wrapped({ xs: List.repeat(1, n), ys: List.repeat(2, n) }),
    \\    second: Wrapped({ xs: List.repeat(3, n), ys: List.repeat(4, n) }),
    \\    writes: n,
    \\}
    \\
    \\grown : List(U64) -> U64
    \\grown = |list| List.len(List.append(list, 9))
    \\
    \\wrapped_len : Wrapped -> U64
    \\wrapped_len = |wrapped| match wrapped {
    \\    Wrapped({ xs, ys }) => List.len(xs) + List.len(ys)
    \\    Missing => 0
    \\}
    \\
;

// https://github.com/roc-lang/roc/issues/12971
//
// Each tag union is read out of the dying record and its payload's lists are
// consumed one at a time. The union read takes its slot, so it holds the
// union's unit and its payload's lists leave by takes: no field read in
// `main` retains.
test "field takes: a tag union read out of a dying record dismantles through its payload" {
    const allocator = std.testing.allocator;
    const source = record_of_wrapped_lists_source ++
        \\main : U64 -> U64
        \\main = |n| {
        \\    state = make(n)
        \\    a = match state.first {
        \\        Wrapped({ xs, ys }) => grown(xs) + grown(ys)
        \\        Missing => 0
        \\    }
        \\    b = match state.second {
        \\        Wrapped({ xs, ys }) => grown(xs) + grown(ys)
        \\        Missing => 0
        \\    }
        \\    a + b + state.writes
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer lowered.deinit(allocator);

    const counts = try mainFieldReadTakes(allocator, &lowered.lowered);
    try std.testing.expectEqual(@as(usize, 2), counts.tag_union_reads);
    try std.testing.expectEqual(@as(usize, 2), counts.tag_union_takes);
    try std.testing.expectEqual(@as(usize, 0), try mainFieldReadRetainCount(allocator, &lowered.lowered));
}

// The record is passed on whole after its unions' lists were consumed, so no
// slot may leave it: the union reads stay borrowed views and their payloads
// dismantle nothing.
test "field takes: a tag union read out of a record used whole afterwards stays a view" {
    const allocator = std.testing.allocator;
    const source = record_of_wrapped_lists_source ++
        \\total : State -> U64
        \\total = |state| wrapped_len(state.first) + wrapped_len(state.second) + state.writes
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    state = make(n)
        \\    a = match state.first {
        \\        Wrapped({ xs, ys }) => grown(xs) + grown(ys)
        \\        Missing => 0
        \\    }
        \\    a + total(state)
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer lowered.deinit(allocator);

    const counts = try mainFieldReadTakes(allocator, &lowered.lowered);
    try std.testing.expectEqual(@as(usize, 1), counts.tag_union_reads);
    try std.testing.expectEqual(@as(usize, 0), counts.tag_union_takes);
}

// The same union is read out of the record a second time after its lists
// were consumed. The second read observes the slot the first would have
// taken, so the first stays a borrowed view.
test "field takes: a tag union read again after its payload was consumed stays a view" {
    const allocator = std.testing.allocator;
    const source = record_of_wrapped_lists_source ++
        \\main : U64 -> U64
        \\main = |n| {
        \\    state = make(n)
        \\    a = match state.first {
        \\        Wrapped({ xs, ys }) => grown(xs) + grown(ys)
        \\        Missing => 0
        \\    }
        \\    a + wrapped_len(state.first)
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer lowered.deinit(allocator);

    const counts = try mainFieldReadTakes(allocator, &lowered.lowered);
    try std.testing.expectEqual(@as(usize, 2), counts.tag_union_reads);
    try std.testing.expectEqual(@as(usize, 0), counts.tag_union_takes);
}

test "field takes dismantle a Try whose caller match tag reachability folded" {
    const allocator = std.testing.allocator;
    const source =
        \\Pair : { a : List(U16), b : List(U16) }
        \\
        \\step : List(U16), List(U16), U64 -> Try(Pair, [Bug])
        \\step = |a, b0, i| {
        \\    if i > 100 {
        \\        return Ok({ a, b: b0 })
        \\    } else {
        \\    }
        \\    var $b = b0
        \\    var $j = 0.U64
        \\    while $j < i {
        \\        $b = match List.set($b, $j, 1) {
        \\            Ok(next) => next
        \\            Err(_) => crash "unreachable"
        \\        }
        \\        $j = $j + 1
        \\    }
        \\    Ok({ a, b: $b })
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    var $a = List.repeat(0.U16, 8)
        \\    var $b = List.repeat(0.U16, 8)
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        pair = match step($a, $b, $i) {
        \\            Ok(p) => p
        \\            Err(_) => crash "step"
        \\        }
        \\        $a = List.set(pair.a, $i, 2) ?? pair.a
        \\        $b = pair.b
        \\        $i = $i + 1
        \\    }
        \\    (List.get($a, 3) ?? 0).to_u64() + (List.get($b, 2) ?? 0).to_u64()
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .tag_reachability = true,
    });
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var main_retained: ?usize = null;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (!std.mem.eql(u8, name, "main")) continue;
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const retained = try fieldReadRetainCount(allocator, &lowered.lowered, proc_id);
        main_retained = (main_retained orelse 0) + retained;
    }
    try std.testing.expect(main_retained != null);
    try std.testing.expectEqual(@as(usize, 0), main_retained.?);
}

// Repro for https://github.com/roc-lang/roc/issues/12063
//
// The early `return` keeps `step` out of line, so `main` reads `pair.a` from
// the call's record result, and the default arm of `??` assigns that field straight
// into the loop's join result cell. The take still moves the record's unit
// into the cell, so the list `main` hands around the loop through `step` stays
// unique and its `List.set` needs no runtime uniqueness check.
test "a field take assigned into a join result cell keeps a loop list unique" {
    const allocator = std.testing.allocator;
    const source =
        \\Pair : { a : List(U16), b : List(U16) }
        \\
        \\step : List(U16), List(U16), U64 -> Pair
        \\step = |a, b0, i| {
        \\    if i > 100 {
        \\        return { a, b: b0 }
        \\    } else {
        \\    }
        \\    { a, b: List.set(b0, i, 1) ?? b0 }
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    var $a = List.repeat(0.U16, 8)
        \\    var $b = List.repeat(0.U16, 8)
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        pair = step($a, $b, $i)
        \\        $a = List.set(pair.a, $i, 2) ?? pair.a
        \\        $b = pair.b
        \\        $i = $i + 1
        \\    }
        \\    (List.get($a, 3) ?? 0).to_u64() + (List.get($b, 2) ?? 0).to_u64()
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .tag_reachability = true,
    });
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var main_sets: ?ListSetCounts = null;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (!std.mem.eql(u8, name, "main")) continue;
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const sets = listSetCounts(store, proc_id);
        var total = main_sets orelse ListSetCounts{};
        total.checked += sets.checked;
        total.check_free += sets.check_free;
        main_sets = total;
    }
    try std.testing.expect(main_sets != null);
    try std.testing.expect(main_sets.?.check_free >= 1);
    try std.testing.expectEqual(@as(usize, 0), main_sets.?.checked);
}

// The `Try` is bound to a name and matched afterwards, so specialization
// delivers it through a join point. The jump that supplies it must build the
// tag in the join's parameter, where fusion sees it; otherwise the fallback
// list stays alive across `List.set` and every set copies.
test "a Try bound to a name before its match keeps a fallback loop list unique" {
    const allocator = std.testing.allocator;
    const source =
        \\main : U64 -> U64
        \\main = |n| {
        \\    var $list = List.repeat(0.U16, 8)
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        result = List.set($list, $i, 1)
        \\        $list = match result {
        \\            Ok(updated) => updated
        \\            Err(_) => $list
        \\        }
        \\        $i = $i + 1
        \\    }
        \\    (List.get($list, 3) ?? 0).to_u64()
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .tag_reachability = true,
    });
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var main_sets: ?ListSetCounts = null;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (!std.mem.eql(u8, name, "main")) continue;
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const sets = listSetCounts(store, proc_id);
        var total = main_sets orelse ListSetCounts{};
        total.checked += sets.checked;
        total.check_free += sets.check_free;
        main_sets = total;
    }
    try std.testing.expect(main_sets != null);
    try std.testing.expect(main_sets.?.check_free >= 1);
    try std.testing.expectEqual(@as(usize, 0), main_sets.?.checked);
}

// `mid` never constrains its list parameter, so it is generalized: the call
// from `outer` is checked at an instance of its type and its recursive call at
// the type itself. Both name one specialization, whose body declares `leaf`
// once.
test "a recursive call in a generalized local function reuses the specialization in progress" {
    const allocator = std.testing.allocator;
    const source =
        \\main : U64 -> U64
        \\main = |start| {
        \\    outer = |list, i| {
        \\        if i >= 4 {
        \\            list
        \\        } else if i > 100 {
        \\            outer(list, i + 1)
        \\        } else {
        \\            step = i + 3
        \\            mid = |s, cs| {
        \\                if s >= 8 {
        \\                    cs
        \\                } else {
        \\                    leaf = |c, cp| {
        \\                        if c >= 8 {
        \\                            cp
        \\                        } else {
        \\                            leaf(c + step, cp)
        \\                        }
        \\                    }
        \\                    mid(s + step, leaf(s, cs))
        \\                }
        \\            }
        \\            outer(mid(i, list), i + 1)
        \\        }
        \\    }
        \\    List.len(outer(List.repeat(0.U8, 8), start))
        \\}
    ;

    var lowered = try lowerModule(allocator, source, .wrappers);
    defer lowered.deinit(allocator);
}

// `put` returns its `Try` from nested branches. Binding that result before
// matching on it, with the loop list as the `Err` arm's result, must send
// each branch straight to the arm it selects: a `Try` rebuilt at a join would
// keep the list alive across the `List.set` calls that consume it, and every
// set would copy.
test "a let-bound Try built in nested branches keeps a fallback loop list unique" {
    const allocator = std.testing.allocator;
    const source =
        \\put : List(U16), U64, U16 -> Try(List(U16), [OutOfBounds])
        \\put = |list, index, value| {
        \\    if index < List.len(list) {
        \\        if value > 7 {
        \\            Ok(List.set(list, index, value) ?? list)
        \\        } else {
        \\            Ok(List.set(list, index, 0) ?? list)
        \\        }
        \\    } else {
        \\        Err(OutOfBounds)
        \\    }
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    var $list = List.repeat(0.U16, 8)
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        result = put($list, $i, $i.to_u16_wrap())
        \\        $list = match result {
        \\            Ok(updated) => updated
        \\            Err(_) => $list
        \\        }
        \\        $i = $i + 1
        \\    }
        \\    (List.get($list, 3) ?? 0).to_u64()
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .tag_reachability = true,
    });
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var main_sets: ?ListSetCounts = null;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (!std.mem.eql(u8, name, "main")) continue;
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const sets = listSetCounts(store, proc_id);
        var total = main_sets orelse ListSetCounts{};
        total.checked += sets.checked;
        total.check_free += sets.check_free;
        main_sets = total;
    }
    try std.testing.expect(main_sets != null);
    try std.testing.expect(main_sets.?.check_free >= 1);
    try std.testing.expectEqual(@as(usize, 0), main_sets.?.checked);
}

// Repro for https://github.com/roc-lang/roc/issues/12420
//
// Each loop passes `at_pos`'s fresh, dying record result straight into `add`,
// so the call must select `add`'s owned field-take variant: that variant takes
// `items` from the record instead of retaining it before `List.append`'s
// uniqueness check, so the append grows the list in place. A string-pattern
// `match` elsewhere in the loop body is unrelated to the record and must not
// change that choice; the `==` form of the same loops is the control. Two
// loops give `add` and `at_pos` two call sites, so the inline plan keeps both
// procedures. Release SpecConstr inlines both where the loops take their
// records apart, so the program is lowered as dev builds lower it.
test "issue 12420 a string match in a loop keeps dying call arguments on the owned variant" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, k: []const u8 }{
        .{ .name = "equality", .k = "        k = if $s.name == \"a\" 1 else 3\n" },
        .{ .name = "string match", .k =
        \\        k = match $s.name {
        \\            "a" => 1
        \\            _ => 3
        \\        }
        \\
        },
    };

    for (cases) |case| {
        const fill_head =
            \\ = |n| {
            \\    var $s = { name: "a", pos: 0, items: [] }
            \\    var $i = 0
            \\    while $i < n {
            \\
        ;
        const fill_tail =
            \\        $s = add(at_pos($s, $i), k)
            \\        $i = $i + 1
            \\    }
            \\    $s.items
            \\}
            \\
            \\
        ;
        const source = try std.mem.concat(allocator, u8, &.{
            \\State : { name : Str, pos : U64, items : List(U64) }
            \\
            \\add : State, U64 -> State
            \\add = |{ name, pos, items }, x| { name, pos, items: items.append(x) }
            \\
            \\at_pos : State, U64 -> State
            \\at_pos = |{ name, pos: _, items }, pos| { name, pos, items }
            \\
            \\fill_a : U64 -> List(U64)
            \\fill_a
            ,
            fill_head,
            case.k,
            fill_tail,
            \\fill_b : U64 -> List(U64)
            \\fill_b
            ,
            fill_head,
            case.k,
            fill_tail,
            \\main : U64 -> U64
            \\main = |n| fill_a(n).len() + fill_b(n + 1).len()
            ,
        });
        defer allocator.free(source);

        var lowered = try lowerModuleWithOptions(allocator, source, .wrappers, .{
            .spec_constr_clone_inlining = lir.CheckedPipeline.dev_spec_constr_clone_inlining,
        });
        defer lowered.deinit(allocator);

        const store = &lowered.lowered.lir_result.store;
        var work = std.ArrayList(LIR.LirProcSpecId).empty;
        defer work.deinit(allocator);
        try work.append(allocator, try rootProc(&lowered.lowered));
        var visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
        defer visited.deinit();

        // Every reachable `add` procedure is one the loops actually call.
        var add_count: usize = 0;
        var add_retained: usize = 0;
        while (work.pop()) |proc_id| {
            const visited_entry = try visited.getOrPut(proc_id);
            if (visited_entry.found_existing) continue;

            if (store.procDebugName(proc_id)) |name| {
                if (std.mem.eql(u8, name, "add") and store.getProcSpecImmediate(proc_id).body != .none) {
                    add_count += 1;
                    add_retained += try fieldReadRetainCount(allocator, &lowered.lowered, proc_id);
                }
            }

            const calls = try collectAssignCallProcs(allocator, &lowered.lowered, proc_id);
            defer allocator.free(calls);
            for (calls) |call| try work.append(allocator, call);
        }

        if (add_retained != 0) {
            std.debug.print("{s}: reachable `add` procedures retain {d} field read(s)\n", .{ case.name, add_retained });
        }
        try std.testing.expect(add_count >= 1);
        try std.testing.expectEqual(@as(usize, 0), add_retained);
    }
}

// A record result built past a loop whose body rebinds list state in an `if`
// statement and a `match` statement. Every arm of those statements ends in a
// jump to the rebinding join, so neither statement has a value to join.
const rebinding_record_result_source =
    \\step : List(U16), List(U16), List(U32), List(U32), U64, U64 -> { tab : List(U16), child : List(U16), cache_len : List(U32), cache_off : List(U32), ptr : U64 }
    \\step = |tab0, child0, cache_len0, cache_off0, ptr0, pos| {
    \\    var $tab = tab0
    \\    var $child = child0
    \\    var $cache_len = cache_len0
    \\    var $cache_off = cache_off0
    \\    var $ptr = ptr0
    \\    slot = pos.times_wrap(2654435761).bitwise_and(4095)
    \\    node = List.get($tab, slot) ?? 0
    \\    $tab = match List.set($tab, slot, pos.to_u16_wrap()) {
    \\        Ok(next) => next
    \\        Err(_) => crash "tab"
    \\    }
    \\    pending_lt = pos.bitwise_and(32767).times_wrap(2)
    \\    if node.to_u64() <= pos.bitwise_and(0xFF) {
    \\        $child = match List.set($child, pending_lt, 0) {
    \\            Ok(next) => next
    \\            Err(_) => crash "child"
    \\        }
    \\        return { tab: $tab, child: $child, cache_len: $cache_len, cache_off: $cache_off, ptr: $ptr }
    \\    } else {
    \\    }
    \\    var $node = node.to_u64()
    \\    var $depth = 8.U64
    \\    var $walking = 1.U64
    \\    while $walking != 0 {
    \\        cslot = $node.bitwise_and(32767).times_wrap(2)
    \\        next = (List.get($child, cslot) ?? 0).to_u64()
    \\        if next > 7 {
    \\            $cache_len = match List.set($cache_len, $ptr, next.to_u32_wrap()) {
    \\                Ok(next2) => next2
    \\                Err(_) => crash "cache_len"
    \\            }
    \\            $cache_off = match List.set($cache_off, $ptr, pos.minus_wrap(next).to_u32_wrap()) {
    \\                Ok(next2) => next2
    \\                Err(_) => crash "cache_off"
    \\            }
    \\            $ptr = $ptr.plus_wrap(1)
    \\        } else {
    \\        }
    \\        match List.set($child, cslot, $node.to_u16_wrap()) {
    \\            Ok(next2) => {
    \\                $child = next2
    \\            }
    \\            Err(_) => {
    \\                $walking = 0
    \\            }
    \\        }
    \\        $node = next
    \\        $depth = $depth.minus_wrap(1)
    \\        if $depth == 0 or $node == 0 {
    \\            $walking = 0
    \\        } else {
    \\        }
    \\    }
    \\    { tab: $tab, child: $child, cache_len: $cache_len, cache_off: $cache_off, ptr: $ptr }
    \\}
    \\
    \\main : U64
    \\main = {
    \\    var $tab = List.repeat(0.U16, 4096)
    \\    var $child = List.repeat(0.U16, 65536)
    \\    var $cache_len = List.repeat(0.U32, 1024)
    \\    var $cache_off = List.repeat(0.U32, 1024)
    \\    var $ptr = 0.U64
    \\    var $pos = 0.U64
    \\    var $sum = 0.U64
    \\    while $pos < 100000 {
    \\        matches_at = $ptr
    \\        adv = step($tab, $child, $cache_len, $cache_off, $ptr, $pos)
    \\        $tab = adv.tab
    \\        $child = adv.child
    \\        $cache_len = adv.cache_len
    \\        $cache_off = adv.cache_off
    \\        $ptr = adv.ptr
    \\        var $best = 0.U64
    \\        if $ptr > matches_at {
    \\            $best = (List.get($cache_len, $ptr.minus_wrap(1)) ?? 0).to_u64()
    \\        } else {
    \\        }
    \\        $cache_len = match List.set($cache_len, $ptr, $ptr.minus_wrap(matches_at).to_u32_wrap()) {
    \\            Ok(next) => next
    \\            Err(_) => crash "cache_len"
    \\        }
    \\        $cache_off = match List.set($cache_off, $ptr, $best.to_u32_wrap()) {
    \\            Ok(next) => next
    \\            Err(_) => crash "cache_off"
    \\        }
    \\        $ptr = $ptr.plus_wrap(1)
    \\        if $ptr >= 1000 {
    \\            $sum = $sum + (List.get($cache_off, 500) ?? 0).to_u64()
    \\            $ptr = 0
    \\        } else {
    \\        }
    \\        $pos = $pos + 1
    \\    }
    \\    $sum + $ptr
    \\}
;

// Lowering declares an `if`/`match` value join only when some branch falls
// through to it. With no join for the statements in `step`'s loop, there is
// no dead write from a branch-local into the record result's cell, so ARC
// summarizes the record `step` returns field by field: the cache lists come
// back unique whenever they went in unique, and the caller's writes into
// them after each call need no runtime uniqueness check.
test "a record returned past a rebinding if keeps its fields' unique-return facts" {
    const allocator = std.testing.allocator;
    var lowered = try lowerModuleWithOptions(allocator, rebinding_record_result_source, .wrappers, .{});
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    const root_sets = listSetCounts(store, try rootProc(&lowered.lowered));
    try std.testing.expectEqual(@as(usize, 2), root_sets.check_free);
    try std.testing.expectEqual(@as(usize, 0), root_sets.checked);
}

// A record of lists updated through a helper function stays in place: the
// call site demands a mode-specialized variant whose owned parameter lets the
// field reads take, so no emitted variant both mutates a list and retains a
// field read. This is the record-state-through-a-call shape hash-table
// updates lower to.
test "owned variants take a helper parameter's fields at the call" {
    const allocator = std.testing.allocator;
    const source =
        \\step : { a : List(I64), b : List(I64) }, U64, I64 -> { s : { a : List(I64), b : List(I64) }, prev : I64 }
        \\step = |st, i, v| {
        \\    prev = List.get(st.a, i) ?? 0
        \\    s1 = { a: List.set(st.a, i, v) ?? st.a, b: st.b }
        \\    s2 = { ..s1, b: List.set(s1.b, i, prev) ?? s1.b }
        \\    { s: s2, prev }
        \\}
        \\
        \\main : I64
        \\main = {
        \\    var $st = { a: List.repeat(0.I64, 8), b: List.repeat(0.I64, 8) }
        \\    var $i = 0.U64
        \\    var $v = 5.I64
        \\    var $acc = 0.I64
        \\    while $i < 8 {
        \\        r = step($st, $i, $v)
        \\        $st = r.s
        \\        $acc = $acc + r.prev
        \\        $v = $v + 1
        \\        $i = $i + 1
        \\    }
        \\    $acc + (List.get($st.a, 3) ?? 0) + (List.get($st.b, 2) ?? 0)
        \\}
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    const store = &optimized.lowered.lir_result.store;
    var mutating_retain_free: usize = 0;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const proc = store.getProcSpec(proc_id);
        if (proc.body == .none) continue;
        const sets = listSetCounts(store, proc_id);
        if (sets.checked + sets.check_free == 0) continue;
        const retained = try fieldReadRetainCount(allocator, &optimized.lowered, proc_id);
        if (retained == 0) mutating_retain_free += 1;
    }
    // At least the specialized variant of `step` mutates without retaining.
    try std.testing.expect(mutating_retain_free >= 1);

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &optimized.lowered.lir_result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &optimized.lowered.lir_result.store,
        &optimized.lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();

    const result = try interpreter.eval(.{ .proc_id = try rootProc(&optimized.lowered) });
    switch (result) {
        .value => |value| try std.testing.expectEqual(@as(i64, 8), value.read(i64)),
    }
}

const ListSetCounts = struct {
    /// `list_set` statements that keep their runtime uniqueness check.
    checked: usize = 0,
    /// `list_set` statements ARC proved unique and marked check-free.
    check_free: usize = 0,
};

fn listSetCounts(store: *const lir.LirStore, proc_id: LIR.LirProcSpecId) ListSetCounts {
    var counts: ListSetCounts = .{};
    const proc = store.getProcSpec(proc_id);
    const body = proc.body.get() orelse return counts;
    var cursor_stack: [256]LIR.CFStmtId = undefined;
    var top: usize = 0;
    cursor_stack[top] = body;
    top += 1;
    var seen = std.bit_set.ArrayBitSet(usize, 1 << 20).empty;
    while (top > 0) {
        top -= 1;
        const cursor = cursor_stack[top];
        if (seen.isSet(@backingInt(cursor))) continue;
        seen.set(@backingInt(cursor));
        switch (store.getCFStmtImmediate(cursor).*) {
            .assign_low_level => |stmt| {
                if (stmt.op == .list_set) {
                    if (store.stmtRowOrDefault(stmt.extra).unique_args == 0) counts.checked += 1 else counts.check_free += 1;
                }
                if (top < cursor_stack.len) {
                    cursor_stack[top] = stmt.next;
                    top += 1;
                }
            },
            inline .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .dyn, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .incref, .decref, .decref_if_initialized, .free => |stmt| {
                if (top < cursor_stack.len) {
                    cursor_stack[top] = stmt.next;
                    top += 1;
                }
            },
            .join => |stmt| {
                if (top + 1 < cursor_stack.len) {
                    cursor_stack[top] = stmt.body;
                    cursor_stack[top + 1] = stmt.remainder;
                    top += 2;
                }
            },
            .switch_stmt => |stmt| {
                const heads = store.getCFSwitchBranches(stmt.branches);
                for (0..GuardedList.borrowLen(heads)) |i| {
                    if (top < cursor_stack.len) {
                        cursor_stack[top] = GuardedList.at(heads, i).body;
                        top += 1;
                    }
                }
                if (top < cursor_stack.len) {
                    cursor_stack[top] = stmt.default_branch;
                    top += 1;
                }
                if (stmt.continuation) |continuation| {
                    if (top < cursor_stack.len) {
                        cursor_stack[top] = continuation;
                        top += 1;
                    }
                }
            },
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            => {},
        }
    }
    return counts;
}

// Repro for https://github.com/roc-lang/roc/issues/10435: SpecConstr must
// preserve the two observed loop results without mutating frozen Monotype type
// data while removing the unused third result.
test "issue 10435 SpecConstr preserves frozen types for partially used while state" {
    const allocator = std.testing.allocator;
    const source =
        \\main : U64
        \\main = {
        \\    var $x = 0.U64
        \\    var $y = 0.U64
        \\    var $unused = 0.U64
        \\    while $x < 3 {
        \\        $x = $x + 1
        \\        $y = $y + 2
        \\        $unused = $unused + 3
        \\    }
        \\    $x + $y
        \\}
    ;

    var lifted = try liftModuleAfterSpecConstr(allocator, source);
    defer lifted.deinit(allocator);
    try std.testing.expect(lifted.lifted.types.isFrozen());

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &optimized.lowered.lir_result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &optimized.lowered.lir_result.store,
        &optimized.lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();

    const result = try interpreter.eval(.{ .proc_id = try rootProc(&optimized.lowered) });
    switch (result) {
        .value => |value| try std.testing.expectEqual(@as(u64, 9), value.read(u64)),
    }
}

// Repro for the ARC certifier failure behind
// https://github.com/roc-lang/roc/issues/10461: ScalarizeJoins treated a
// neighboring join's parameter as a splattable wrapper temporary because its
// only initialization was a struct literal and its only use was a
// `set_local initialize_join_param` copy. Splatting deleted the literal—
// that join's edge initialization—leaving the parameter uninitialized, so
// ARC's release of the (unused, refcounted) parameter had nothing to
// release. The parameter must instead be seeded by field reads and dissolve
// on a later fixpoint round.
test "issue 10461 ScalarizeJoins keeps neighboring join parameter initialization" {
    const allocator = std.testing.allocator;
    const source =
        \\main : U64
        \\main = {
        \\    data_len = 300.U64
        \\    var $bytes = List.with_capacity(8.U64)
        \\    var $bitcount = 0.U8
        \\    var $pos = 0.U64
        \\
        \\    while $pos < data_len {
        \\        var $seqs = List.with_capacity(8.U64)
        \\        var $litrun = 0.U64
        \\        var $in_block = True
        \\
        \\        while $in_block {
        \\            if data_len - $pos < 5 {
        \\                var $k = 0.U64
        \\                while $k < data_len - $pos {
        \\                    $litrun = $litrun + 1
        \\                    $pos = $pos + 1
        \\                    $k = $k + 1
        \\                }
        \\                $in_block = False
        \\            } else {
        \\                if $pos % 2 == 1 {
        \\                    $seqs = $seqs.append($litrun)
        \\                    $litrun = 0
        \\                    $pos = $pos + 4
        \\                } else {
        \\                    $litrun = $litrun + 1
        \\                    $pos = $pos + 1
        \\                }
        \\
        \\                if $pos >= data_len {
        \\                    $in_block = False
        \\                } else {}
        \\            }
        \\        }
        \\
        \\        seqs = if $litrun > 0 {
        \\            $seqs.append($litrun)
        \\        } else {
        \\            $seqs
        \\        }
        \\        var $s = 0.U64
        \\        while $s < seqs.len() {
        \\            seq = match seqs.get($s) {
        \\                Ok(v) => v
        \\                Err(_) => 0
        \\            }
        \\            c = $bitcount + seq.to_u8_wrap()
        \\            if c >= 8 {
        \\                $bytes = $bytes.append(c)
        \\                $bitcount = c - 8
        \\            } else {
        \\                $bitcount = c
        \\            }
        \\            $s = $s + 1
        \\        }
        \\    }
        \\
        \\    if $bitcount > 0 {
        \\        $bytes = $bytes.append($bitcount)
        \\    } else {}
        \\    $bytes.len()
        \\}
    ;

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &optimized.lowered.lir_result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &optimized.lowered.lir_result.store,
        &optimized.lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();

    const result = try interpreter.eval(.{ .proc_id = try rootProc(&optimized.lowered) });
    switch (result) {
        .value => |value| try std.testing.expectEqual(@as(u64, 1), value.read(u64)),
    }
}

// Repro for https://github.com/roc-lang/roc/issues/10461: when SpecConstr
// narrows an inner loop's partially demanded results and the continuation
// after that loop ends in the enclosing loop's back edge, inlining the
// continuation at the inner loop's exit site would rebind that `continue` to
// the inner loop. The continuation must stay outside as a join body.
test "issue 10461 SpecConstr keeps outer loop back edge out of inner loop body" {
    const allocator = std.testing.allocator;
    const source =
        \\main : U64
        \\main = {
        \\    var $a = 0.U64
        \\    var $b = 0.U64
        \\    var $c = 0.U64
        \\    var $d = 0.U64
        \\    while $a < 3 {
        \\        var $x = 0.U64
        \\        var $y = 0.U64
        \\        var $z = 0.U64
        \\        while $x < 2 {
        \\            $x = $x + 1
        \\            $y = $y + $a
        \\            $z = $z + 2
        \\        }
        \\        $a = $a + $x
        \\        $b = $b + $y
        \\        $c = $c + 1
        \\        $d = $d + 2
        \\    }
        \\    $a + $b
        \\}
    ;

    var lifted = try liftModuleAfterSpecConstr(allocator, source);
    defer lifted.deinit(allocator);

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &optimized.lowered.lir_result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &optimized.lowered.lir_result.store,
        &optimized.lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();

    const result = try interpreter.eval(.{ .proc_id = try rootProc(&optimized.lowered) });
    switch (result) {
        .value => |value| try std.testing.expectEqual(@as(u64, 8), value.read(u64)),
    }
}

// A selected loop-result ABI applies to every break owned by that loop,
// including breaks nested inside match arms. Rewriting only the terminating
// spine leaves those tuple-valued breaks stamped with the selected scalar type
// and Lambda Solved rejects the inconsistent expression.
test "SpecConstr rewrites nested match breaks with the selected loop exit ABI" {
    const allocator = std.testing.allocator;
    const source =
        \\main : List(U8), U64, U64 -> U64
        \\main = |bytes, a_start, b_start| {
        \\    lo = a_start.min(b_start)
        \\    delta = a_start.max(b_start).minus_saturated(lo)
        \\    var $acc = 0.U64
        \\    var $a = lo
        \\
        \\    while True {
        \\        x = match U64.from_le_bytes(bytes, $a) {
        \\            Ok(v) => v
        \\            Err(_) => break
        \\        }
        \\        y = match U64.from_le_bytes(bytes, $a.plus_wrap(delta)) {
        \\            Ok(v) => v
        \\            Err(_) => break
        \\        }
        \\        if x != y {
        \\            return $acc.plus_wrap(U64.count_trailing_zero_bits(x.bitwise_xor(y)).to_u64() // 8)
        \\        }
        \\        $acc = $acc.plus_wrap(8)
        \\        $a = $a.plus_wrap(8)
        \\    }
        \\
        \\    while True {
        \\        p = match bytes.get($a) {
        \\            Ok(v) => v
        \\            Err(_) => break
        \\        }
        \\        q = match bytes.get($a.plus_wrap(delta)) {
        \\            Ok(v) => v
        \\            Err(_) => break
        \\        }
        \\        if p != q { break }
        \\        $acc = $acc.plus_wrap(1)
        \\        $a = $a.plus_wrap(1)
        \\    }
        \\
        \\    $acc
        \\}
    ;

    var lowered = try lowerModule(allocator, source, .wrappers);
    defer lowered.deinit(allocator);
}

test "issue 10354 undefined identifier in expression does not panic monotype lowering" {
    const allocator = std.testing.allocator;
    const source =
        \\undefined
    ;

    _ = lowerModule(allocator, source, .wrappers) catch |err| switch (err) {
        error.TypeCheckError, error.ParseError => {},
        error.AccessDenied,
        error.AntivirusInterference,
        error.BadPathName,
        error.BitcodeParseError,
        error.BrokenPipe,
        error.Canceled,
        error.CompilationFailed,
        error.ConnectionResetByPeer,
        error.Crash,
        error.CreateFileMappingFailed,
        error.DevBackendUnavailable,
        error.DeviceBusy,
        error.DiskQuota,
        error.DivisionByZero,
        error.ElfHashTableNotFound,
        error.ElfStringSectionNotFound,
        error.ElfSymSectionNotFound,
        error.EmptyCode,
        error.EntrypointNotFound,
        error.EvaluationFailed,
        error.ExpectErr,
        error.FileBusy,
        error.FileLocksUnsupported,
        error.FileNotFound,
        error.FileTooBig,
        error.FtruncateFailed,
        error.HostedFunctionNotBound,
        error.InputOutput,
        error.Internal,
        error.InvalidHandle,
        error.InvalidHostedFunctionSignature,
        error.InvalidLirImage,
        error.InvalidUtf8,
        error.IsDir,
        error.LinkFailed,
        error.LlvmBackendUnavailable,
        error.LlvmModuleVerificationFailed,
        error.LlvmObjectEmitFailed,
        error.LockViolation,
        error.LockedMemoryLimitExceeded,
        error.MapViewOfFileFailed,
        error.MappingAlreadyExists,
        error.MemfdCreateFailed,
        error.MemoryMappingNotSupported,
        error.MissingBuiltinBitcode,
        error.MissingCallable,
        error.MissingDbgRoot,
        error.MissingDynamicLinkingInformation,
        error.MissingIterCollectWorker,
        error.MissingProcSpec,
        error.MissingRootProcedure,
        error.MissingSpecializedWorker,
        error.MmapFailed,
        error.ModuleLinkFailed,
        error.MprotectFailed,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoBitcodeModules,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotDir,
        error.NotDynamicLibrary,
        error.NotElfFile,
        error.NotOpenForReading,
        error.NotOpenForWriting,
        error.OpenFileMappingFailed,
        error.OutOfMemory,
        error.PageSizeQueryFailed,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.RuntimeError,
        error.ShmOpenFailed,
        error.ShmUnlinkFailed,
        error.SocketUnconnected,
        error.Streaming,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.TempFileOpenFailed,
        error.TempFileUnlinkFailed,
        error.TestExpectedEqual,
        error.TestUnexpectedResult,
        error.ThreadQuotaExceeded,
        error.Unexpected,
        error.Unseekable,
        error.UnsupportedHostedFunction,
        error.UnsupportedLirImageVersion,
        error.UnsupportedLlvmTriple,
        error.UnsupportedLowLevel,
        error.UnsupportedPlatform,
        error.UnsupportedTarget,
        error.UnwindRegistrationFailed,
        error.VirtualAllocFailed,
        error.VirtualProtectFailed,
        error.FlushInstructionCacheFailed,
        error.WasmExecFailed,
        error.WouldBlock,
        error.WriteFailed,
        => return err,
    };
}

test "issue 10409 duplicate top-level value defs do not panic constant root lookup" {
    const allocator = std.testing.allocator;
    const source =
        \\main : {}
        \\main = {}
        \\x = ()
        \\x = 0
    ;

    var lowered = try lowerModule(allocator, source, .wrappers);
    defer lowered.deinit(allocator);
}

test "issue 10731 mapping over a List-recursive tag union lowers under wrapper inlining" {
    try expectOptimizedDbgEvents(
        \\Tree(a) := [Node(a, List(Tree(a)))]
        \\
        \\tree_map : Tree(a), (a -> b) -> Tree(b)
        \\tree_map = |tree, f|
        \\    match tree {
        \\        Node(value, children) => Node(f(value), children.map(|child| tree_map(child, f)))
        \\    }
        \\
        \\main : {}
        \\main = {
        \\    Node(root, children) = tree_map(Node(1.U64, [Node(2.U64, [])]), |value| Wrap(value))
        \\    dbg root
        \\    dbg children.map(|Node(value, _)| value)
        \\    {}
        \\}
    , &.{ "Wrap(1)", "[Wrap(2)]" });
}

// Repro for https://github.com/roc-lang/roc/issues/10797: a generic
// state-threading function whose returned closure builds a `List` with a
// counted `for` loop, specialized at a call site that supplies a known
// generator. Cloning that closure body must keep the `var $state` parameter
// bound in the clone, so the specialized loop's initial values still name a
// live binding.
test "issue 10797 SpecConstr keeps the threaded var parameter bound in a specialized loop" {
    const allocator = std.testing.allocator;
    const source =
        \\Generator(value) : U32 -> { value : value, state : U32 }
        \\
        \\list : Generator(a), U64 -> Generator(List(a))
        \\list = |generator, length| {
        \\    |var $state| {
        \\        var $result = List.with_capacity(length)
        \\
        \\        for _ in 0..<length {
        \\            { value: item, state: $state } = generator($state)
        \\            $result = $result.append(item)
        \\        }
        \\
        \\        { value: $result, state: $state }
        \\    }
        \\}
        \\
        \\step : Generator(U32)
        \\step = |state| { value: state, state: state + 7 }
        \\
        \\main : U64
        \\main = {
        \\    { value: values, state: final } = list(step, 3)(1234)
        \\    values.sum().to_u64() * 10000 + final.to_u64()
        \\}
    ;

    var lifted = try liftModuleAfterSpecConstr(allocator, source);
    defer lifted.deinit(allocator);

    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &optimized.lowered.lir_result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &optimized.lowered.lir_result.store,
        &optimized.lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();

    // 1234 + 1241 + 1248 = 3723, and the threaded state ends at 1255.
    const result = try interpreter.eval(.{ .proc_id = try rootProc(&optimized.lowered) });
    switch (result) {
        .value => |value| try std.testing.expectEqual(@as(u64, 37231255), value.read(u64)),
    }
}

// A while loop whose mutated state exceeds sixteen locals must still get its
// join parameters scalarized. An unscalarized struct parameter is rebuilt and
// destructured every iteration, and the materialized struct holds a second
// reference to every refcounted field across the body's calls; this turns
// each in-place list update inside the loop into a full copy. The shape here
// mirrors a compressor main loop: nested whiles inside branches, early
// error returns out of the loops, and enough mutated state to overflow a
// too-small scalarization cap.
test "wide loop-carried state scalarizes into flat join params" {
    const allocator = std.testing.allocator;
    const source =
        \\walk : U64 -> Try(U64, [Bug])
        \\walk = |n| {
        \\    var $t1 = List.repeat(0.U16, 64)
        \\    var $t2 = List.repeat(0.U16, 64)
        \\    var $t3 = List.repeat(0.U16, 64)
        \\    var $t4 = List.repeat(0.U32, 64)
        \\    var $t5 = List.repeat(0.U32, 64)
        \\    var $a = 0.U64
        \\    var $b = 1.U64
        \\    var $c = 2.U64
        \\    var $d = 3.U64
        \\    var $e = 4.U64
        \\    var $f = 5.U64
        \\    var $g = 6.U64
        \\    var $h = 7.U64
        \\    var $j = 8.U64
        \\    var $k = 9.U64
        \\    var $l = 10.U64
        \\    var $m = 11.U64
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        if $i.bitwise_and(1) == 0 {
        \\            var $inner = 0.U64
        \\            while $inner < 3 {
        \\                $t1 = match List.set($t1, $i % 64, $i.to_u16_wrap()) {
        \\                    Ok(v) => v
        \\                    Err(_) => return Err(Bug)
        \\                }
        \\                $t4 = match List.set($t4, $i % 64, $i.to_u32_wrap()) {
        \\                    Ok(v) => v
        \\                    Err(_) => return Err(Bug)
        \\                }
        \\                $a = $a + $inner
        \\                $b = $b + $a
        \\                $inner = $inner + 1
        \\            }
        \\        } else {
        \\            $t2 = match List.set($t2, $i % 64, $i.to_u16_wrap()) {
        \\                Ok(v) => v
        \\                Err(_) => return Err(Bug)
        \\            }
        \\            $t3 = match List.set($t3, $i % 64, $i.to_u16_wrap()) {
        \\                Ok(v) => v
        \\                Err(_) => return Err(Bug)
        \\            }
        \\            $t5 = match List.set($t5, $i % 64, $i.to_u32_wrap()) {
        \\                Ok(v) => v
        \\                Err(_) => return Err(Bug)
        \\            }
        \\            $c = $c + $b
        \\            $d = $d + $c
        \\            $e = $e + $d
        \\            $f = $f + $e
        \\            $g = $g + $f
        \\            $h = $h + $g
        \\            $j = $j + $h
        \\            $k = $k + $j
        \\            $l = $l + $k
        \\            $m = $m + $l
        \\        }
        \\        $i = $i + 1
        \\    }
        \\    Ok($a + $b + $c + $d + $e + $f + $g + $h + $j + $k + $l + $m
        \\        + ($t1.get(0) ?? 0).to_u64()
        \\        + ($t2.get(0) ?? 0).to_u64()
        \\        + ($t3.get(0) ?? 0).to_u64()
        \\        + ($t4.get(0) ?? 0).to_u64()
        \\        + ($t5.get(0) ?? 0).to_u64())
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    match walk(n) {
        \\        Ok(v) => v
        \\        Err(_) => 0
        \\    }
        \\}
    ;
    var optimized = try lowerModule(allocator, source, .wrappers);
    defer optimized.deinit(allocator);

    var total_incref: usize = 0;
    var max_join_params: usize = 0;
    const proc_count = optimized.lowered.lir_result.store.getProcSpecs().len;
    for (0..proc_count) |index| {
        const shape = try collectProcShape(allocator, &optimized.lowered, @fromBackingInt(@intCast(@as(u32, @intCast(index)))));
        total_incref += shape.incref_count;
        max_join_params = @max(max_join_params, shape.max_join_param_count);
    }
    // The loop joins carry every mutated var as its own parameter, not one
    // struct whose per-iteration rebuild would alias the lists.
    try std.testing.expect(max_join_params >= 18);
    // With flat parameters the lists stay uniquely owned end to end, so the
    // loops need no refcount traffic at all.
    try std.testing.expectEqual(@as(usize, 0), total_incref);
}

// A helper returning Try({ ...lists... }) called with `?` in a loop is the
// canonical dying-tag-union shape: the Ok payload's lists are read out and
// the union dies inside the matched arm. Field takes must dismantle the
// union—no retain on the extracted lists, and the death point's residual
// dispatch releases nothing on the taken variant—or every list mutation in
// the caller's loop sees count 2 and copies.

// A dominating length guard plus a masked index is how hot table loops
// (hash chains, sliding windows) express in-bounds access: the guard pins
// `len >= 32768` once, the mask pins the index below it, and the range
// prover should fold every per-iteration bounds check in the loop body.
// The loop's back edge sits inside the `??` default's merge region, so
// this also guards the edge classification that keeps entry-invariant
// facts alive across nested join regions.
// A dominating length guard plus a masked index is how hot table loops
// (hash chains, sliding windows) express in-bounds access: the guard pins
// `len >= 32768` once, the mask pins the index below it, and the range
// prover should fold every per-iteration bounds check in the loop body.
// The loop's back edge sits inside the `??` default's merge region, so
// this also guards the edge classification that keeps entry-invariant
// facts alive across nested join regions.

// The matchfinder tables reach their loops through a rebased `var`: the
// local is assigned in both arms of a pre-loop branch and only read inside
// the loop. Its binding must survive into the loop body from the entry
// edges alone; the fact-free first walk of the back edge can never
// re-derive it, or the dominating length guard proves nothing.

// A recursive mention at a constant argument (`Weird(Str)` inside the
// declaration of `Weird(a)`) instantiates one backing per distinct argument
// class and terminates: the mention's checked type is scope-independent, so
// every nesting level presents the same argument cell and the second level
// hits the placeholder registered by the first.
test "recursive nominal mention at a constant argument lowers finitely" {
    const allocator = std.testing.allocator;
    const source =
        \\Weird(a) := [End, Wrap(Weird(Str))].{
        \\    make : a -> Weird(a)
        \\    make = |_| End
        \\
        \\    wrap : Weird(Str) -> Weird(a)
        \\    wrap = |w| Wrap(w)
        \\}
        \\
        \\main : U8
        \\main = {
        \\    w : Weird(U8)
        \\    w = Weird.wrap(Weird.make("s"))
        \\    match w {
        \\        Wrap(_) => 1
        \\        End => 0
        \\    }
        \\}
    ;
    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);
}

// Mutually recursive declarations whose cross-mentions use constant
// arguments are finite, but the declaration of `Alt(x)` also contains
// `List(x)`, whose meaning depends on the enclosing formal binding. A
// nested expansion of `Alt(Str)` reached through `Bare` must instantiate
// `List(Str)` there, not reuse the outer expansion's `List(I64)`; the
// checker-typed pattern match below meets that inner slot and exposes any
// collapsed reuse as a type mismatch.
test "nested expansion of a mutually recursive nominal keeps formal-dependent payloads per level" {
    const allocator = std.testing.allocator;
    const source =
        \\Alt(x) := [Load(List(x)), Wrap(Bare(Str))].{
        \\    load : x -> Alt(x)
        \\    load = |v| Load([v])
        \\}
        \\
        \\Bare(y) := [Tie(Alt(Str)), End]
        \\
        \\main : Str
        \\main = {
        \\    a = Alt.load(42)
        \\    match a {
        \\        Wrap(bare) => match bare {
        \\            Tie(alt) => match alt {
        \\                Load(strs) => strs.get(0) ?? "none"
        \\                Wrap(_) => "wrap"
        \\            }
        \\            End => "end"
        \\        }
        \\        Load(_) => "load"
        \\    }
        \\}
    ;
    var lowered = try lowerMonotypeModule(allocator, source);
    defer lowered.deinit(allocator);
}

// A constant-argument recursive nominal declared in an imported module
// expands its backing inside a fresh cross-module instantiation context;
// the recursive mention's closed checked type memoizes per context, so
// nested expansion levels present one argument cell and the expansion
// terminates there just as it does for a local declaration.
test "imported recursive nominal at a constant argument lowers finitely" {
    const allocator = std.testing.allocator;
    const chain_module =
        \\Chain(a) := [Stop, Link(Chain(Str))].{
        \\    stop : a -> Chain(a)
        \\    stop = |_| Stop
        \\
        \\    link : a, Chain(Str) -> Chain(a)
        \\    link = |_, c| Link(c)
        \\
        \\    depth : Chain(a) -> U8
        \\    depth = |c| match c {
        \\        Stop => 0
        \\        Link(_) => 1
        \\    }
        \\}
    ;
    const source =
        \\import Chain
        \\
        \\main : U8
        \\main = Chain.link(7, Chain.stop("s")).depth()
    ;

    const counters = try monotypeCountersForModuleWithImports(allocator, source, &.{
        .{ .name = "Chain", .source = chain_module },
    });
    try std.testing.expect(counters.nominal_backing_instantiations >= 1);
}

// Regression for https://github.com/roc-lang/roc/issues/11092.
// A single-use helper's inlined loop must not prevent either self-tail call
// from becoming a back-edge, even when lowering shares the continuation.
test "tail calls behind an inlined loop still become jumps" {
    const allocator = std.testing.allocator;
    const source =
        \\total : List(U64) -> U64
        \\total = |ys| {
        \\    var $sum = 0
        \\    for y in ys {
        \\        $sum = $sum + y
        \\    }
        \\    $sum
        \\}
        \\
        \\walk : List(U64), U64, U64 -> U64
        \\walk = |xs, n, acc| {
        \\    if n == 0 {
        \\        acc
        \\    } else {
        \\        t = total(xs)
        \\        if t % 2 == 0 {
        \\            walk(xs, n - 1, acc + t)
        \\        } else {
        \\            walk(xs, n - 1, acc + t + 1)
        \\        }
        \\    }
        \\}
        \\
        \\main : U64
        \\main = walk([1, 2, 3], 2000, 0)
    ;
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
        var lowered_source = try lowerModuleWithOptions(allocator, source, inline_mode, .{});
        defer lowered_source.deinit(allocator);
        const result = &lowered_source.lowered.lir_result;
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        var interpreter = try eval.Interpreter.init(
            allocator,
            &result.store,
            &result.layouts,
            static_strings.view(),
            runtime_env.get_ops(),
        );
        defer interpreter.deinit();
        const evaluated = try interpreter.eval(.{ .proc_id = try rootProc(&lowered_source.lowered) });
        try std.testing.expectEqual(@as(u64, 12_000), evaluated.value.read(u64));
        const walk_proc = blk: {
            for (0..result.store.procSpecCount()) |index| {
                const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
                const name = result.store.procDebugName(proc_id) orelse continue;
                if (std.mem.eql(u8, name, "walk")) break :blk proc_id;
            }
            return error.MissingProcSpec;
        };
        try std.testing.expectEqual(LIR.TailTransform.tce, result.store.getProcSpecImmediate(walk_proc).tail_transform);
    }
}

test "tail-call lowering handles a source loop in both inline modes" {
    const allocator = std.testing.allocator;
    const source =
        \\walk : List(U64), U64, U64 -> U64
        \\walk = |xs, n, acc| {
        \\    if n == 0 {
        \\        acc
        \\    } else {
        \\        var $total = 0
        \\        for y in xs { $total = $total + y }
        \\        walk(xs, n - 1, acc + $total)
        \\    }
        \\}
        \\main : U64
        \\main = walk([1, 2, 3], 2000, 0)
    ;
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
        var lowered = try lowerModuleWithOptions(allocator, source, inline_mode, .{});
        defer lowered.deinit(allocator);
        const result = &lowered.lowered.lir_result;
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        var interpreter = try eval.Interpreter.init(
            allocator,
            &result.store,
            &result.layouts,
            static_strings.view(),
            runtime_env.get_ops(),
        );
        defer interpreter.deinit();
        const evaluated = try interpreter.eval(.{ .proc_id = try rootProc(&lowered.lowered) });
        try std.testing.expectEqual(@as(u64, 12_000), evaluated.value.read(u64));
        var found_walk = false;
        for (0..result.store.procSpecCount()) |index| {
            const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
            const name = result.store.procDebugName(proc_id) orelse continue;
            if (!std.mem.eql(u8, name, "walk")) continue;
            found_walk = true;
            try std.testing.expectEqual(LIR.TailTransform.tce, result.store.getProcSpecImmediate(proc_id).tail_transform);
        }
        try std.testing.expect(found_walk);
    }
}

test "tail-call lowering preserves a failure after a recursive call" {
    const allocator = std.testing.allocator;
    const source =
        \\walk : U64 -> U64
        \\walk = |n| {
        \\    if n == 0 { 0 } else {
        \\        answer = walk(n - 1)
        \\        if n == 2 { crash "after recursion" } else { {} }
        \\        answer
        \\    }
        \\}
        \\main : U64
        \\main = walk(3)
    ;
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
        var lowered = try lowerModuleWithOptions(allocator, source, inline_mode, .{});
        defer lowered.deinit(allocator);
        const result = &lowered.lowered.lir_result;
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
        defer interpreter.deinit();
        try std.testing.expectError(error.Crash, interpreter.eval(.{ .proc_id = try rootProc(&lowered.lowered) }));
    }
}

test "issue 11290: keyed containers preserve runtime contents and shared ownership" {
    const source =
        \\main : U64 -> U64
        \\main = |n| {
        \\    key = Str.repeat("x", n)
        \\    original = Dict.single(key, [key])
        \\    updated = Dict.insert(original, "other", [key])
        \\    set = Set.single(key)
        \\    more = Set.insert(set, "other")
        \\    if Dict.contains(original, "other") { crash "mutated shared dictionary" }
        \\    if Set.contains(set, "other") { crash "mutated shared set" }
        \\    if !Set.contains(more, key) { crash "lost set item" }
        \\    values = match Dict.get(updated, key) {
        \\        Ok(found) => found
        \\        Err(_) => crash "lost dictionary entry"
        \\    }
        \\    if values != [key] { crash "changed dictionary value" }
        \\    Dict.len(updated) + Set.len(more) + List.len(values)
        \\}
    ;
    try expectKeyedContainersEvaluate(source, 5);
}

test "issue 11290: builtin container membership executes in both strategies" {
    try expectKeyedContainersEvaluate(
        \\main : U64 -> U64
        \\main = |n| {
        \\    key = Str.repeat("x", n)
        \\    set = Set.single(key)
        \\    dict = Dict.single(key, n)
        \\    if Set.contains(set, key) and Dict.contains(dict, key) { 1 } else { 0 }
        \\}
    , 1);
}

test "issue 11290: empty and nested containers retain distinct type arguments" {
    try expectKeyedContainersEvaluate(
        \\main : U64 -> U64
        \\main = |n| {
        \\    key = Str.repeat("x", n)
        \\    strings = Set.single(key)
        \\    numbers = Set.single(n)
        \\    dictionary = Dict.single(n, strings)
        \\    empty_dict : Dict(U64, Set(Str))
        \\    empty_dict = Dict.empty()
        \\    empty_set : Set(U64)
        \\    empty_set = Set.empty()
        \\    if Dict.len(empty_dict) != 0 or Set.len(empty_set) != 0 { crash "nonempty container" }
        \\    nested = match Dict.get(dictionary, n) {
        \\        Ok(found) => found
        \\        Err(_) => crash "lost nested container"
        \\    }
        \\    if Set.contains(nested, key) and Set.contains(numbers, n) { 1 } else { 0 }
        \\}
    , 1);
}

test "issue 11358: a Set nested in a Dict keeps each level's type arguments" {
    try expectKeyedContainersEvaluate(
        \\main : U64 -> U64
        \\main = |n| {
        \\    key = Str.repeat("x", n)
        \\    empty : Dict(U64, Set(Str))
        \\    empty = Dict.empty()
        \\    dictionary = empty.insert(n, Set.empty().insert(key).insert("other"))
        \\    nested = match dictionary.get(n) {
        \\        Ok(found) => found
        \\        Err(_) => crash "lost nested set"
        \\    }
        \\    if !nested.contains(key) or !nested.contains("other") { crash "lost set item" }
        \\    dictionary.len() + nested.len()
        \\}
    , 3);
}

test "issue 11358: a Dict nested in a Dict keeps each level's type arguments" {
    try expectKeyedContainersEvaluate(
        \\main : U64 -> U64
        \\main = |n| {
        \\    key = Str.repeat("x", n)
        \\    inner = Dict.empty().insert(key, n).insert("other", 2)
        \\    outer : Dict(Str, Dict(Str, U64))
        \\    outer = Dict.empty().insert("first", inner).insert(key, Dict.single("z", 7))
        \\    found_inner = match outer.get("first") {
        \\        Ok(found) => found
        \\        Err(_) => crash "lost inner dictionary"
        \\    }
        \\    value = match found_inner.get(key) {
        \\        Ok(found) => found
        \\        Err(_) => crash "lost inner entry"
        \\    }
        \\    other = match outer.get(key).map_ok(|d| d.get("z")) {
        \\        Ok(Ok(found)) => found
        \\        _ => crash "lost second inner entry"
        \\    }
        \\    value + other + outer.len()
        \\}
    , 49);
}

test "issue 11358: a generic function reads a Dict nested in a Dict" {
    try expectKeyedContainersEvaluate(
        \\total : Dict(k, Dict(k2, v)), k -> U64 where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
        \\total = |outer, key| match outer.get(key) {
        \\    Ok(inner) => inner.len()
        \\    Err(_) => 0
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    key = Str.repeat("x", n)
        \\    outer = Dict.empty().insert(key, Dict.empty().insert(n, "a").insert(n + 1, "b")).insert("other", Dict.single(0.U64, "c"))
        \\    total(outer, key) + total(outer, "other") + total(outer, "missing")
        \\}
    , 3);
}

test "issue 11358: a nominal nested in itself crosses generic workers" {
    try expectKeyedContainersEvaluate(
        \\Box2(a) := { item : a, count : U64 }
        \\Wrap(a) := [W(a)]
        \\
        \\nest : a -> Box2(Box2(a))
        \\nest = |x| { item: { item: x, count: 1 }, count: 2 }
        \\
        \\inner_item : Box2(Box2(a)) -> a
        \\inner_item = |b| b.item.item
        \\
        \\double : a -> Wrap(Wrap(a))
        \\double = |x| W(W(x))
        \\
        \\unwrap2 : Wrap(Wrap(a)) -> a
        \\unwrap2 = |W(W(y))| y
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    key = Str.repeat("x", n)
        \\    concrete : Box2(Box2(Str))
        \\    concrete = { item: { item: key, count: 1 }, count: 2 }
        \\    from_generic = inner_item(nest(key))
        \\    from_concrete = inner_item(concrete)
        \\    unwrapped = unwrap2(double(key))
        \\    list = unwrap2(W(W([n])))
        \\    Str.count_utf8_bytes(from_generic) + Str.count_utf8_bytes(from_concrete) + Str.count_utf8_bytes(unwrapped) + List.len(list) + inner_item(nest(n))
        \\}
    , 161);
}

fn expectKeyedContainersEvaluate(source: []const u8, expected: u64) (TestError || eval.Interpreter.Error || eval.RuntimeHostEnv.LeakError)!void {
    const allocator = std.testing.allocator;
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var lowered = try lowerModuleWithOptions(allocator, source, .none, .{
            .specialization_strategy = strategy,
        });
        defer lowered.deinit(allocator);
        const result = &lowered.lowered.lir_result;
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        {
            var static_data = try FrozenStaticData.init(allocator, &lowered.lowered);
            defer static_data.deinit();
            var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
            defer static_strings.deinit();
            var interpreter = try eval.Interpreter.init(
                allocator,
                &result.store,
                &result.layouts,
                static_strings.view(),
                runtime_env.get_ops(),
            );
            defer interpreter.deinit();
            static_data.install(&interpreter);
            var count: u64 = 40;
            const evaluated = try interpreter.eval(.{
                .proc_id = try rootProc(&lowered.lowered),
                .arg_layouts = &.{.u64},
                .arg_ptr = @ptrCast(&count),
            });
            try std.testing.expectEqual(expected, evaluated.value.read(u64));
        }
        try runtime_env.checkForLeaks();
    }
}

test "tail-call lowering loops a boxy self-call whose resolved ABI needs no return adaptation" {
    const allocator = std.testing.allocator;
    const source =
        \\walk : U64, U64 -> U64
        \\walk = |n, acc| if n == 0 { acc } else { walk(n - 1, acc + 1) }
        \\main : U64
        \\main = walk(20, 0)
    ;
    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{
        .specialization_strategy = .boxy,
    });
    defer lowered.deinit(allocator);
    const result = &lowered.lowered.lir_result;
    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        &result.store,
        &result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();
    const evaluated = try interpreter.eval(.{ .proc_id = try rootProc(&lowered.lowered) });
    try std.testing.expectEqual(@as(u64, 20), evaluated.value.read(u64));
    var found_walk = false;
    for (0..result.store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
        const name = result.store.procDebugName(proc_id) orelse continue;
        if (!std.mem.eql(u8, name, "walk")) continue;
        found_walk = true;
        // The self-call is emitted before `walk`'s body exists, so it starts
        // on the provisional descriptor ABI; `walk` returns no runtime
        // descriptor, so the call is replaced by its static form before the
        // tail-call proof runs, and nothing adapts its result on the way out.
        try std.testing.expectEqual(LIR.TailTransform.tce, result.store.getProcSpecImmediate(proc_id).tail_transform);
    }
    try std.testing.expect(found_walk);
}

fn expectBoundedCountLoop(strategy: base.SpecializationStrategy, comptime ok_inside: bool) TestError!void {
    const allocator = std.testing.allocator;
    const record = "{ value: i, values }";
    const start = "loop(0.U64, [1.U64])";
    const source =
        \\count = |limit| {
        \\    loop = |i, values| {
        \\        if i == limit {
        \\
    ++ (if (ok_inside) "            Ok(" ++ record ++ ")\n" else "            " ++ record ++ "\n") ++
        \\        } else if i < 50000 {
        \\            loop(i + 1, values)
        \\        } else {
        \\            loop(i + 1, values)
        \\        }
        \\    }
        \\
    ++ (if (ok_inside) "    " ++ start ++ "\n" else "    Ok(" ++ start ++ ")\n") ++
        \\}
        \\main : Bool
        \\main = count(3.U64) == Ok({ value: 3, values: [1] })
    ;
    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{ .specialization_strategy = strategy });
    defer lowered.deinit(allocator);
    const result = &lowered.lowered.lir_result;
    const counts = try procsNamed(allocator, result, "count");
    defer allocator.free(counts);
    try std.testing.expectEqual(@as(usize, 1), counts.len);
    // The local loop has no stable debug name; it is count's only direct callee.
    const callees = try collectAssignCallProcs(allocator, &lowered.lowered, counts[0]);
    defer allocator.free(callees);
    try std.testing.expectEqual(@as(usize, 1), callees.len);
    const loop = callees[0];
    const body = result.store.getProcSpecImmediate(loop).body.get().?;
    var walk = try lir.BodyClone.ReachableStmts.init(&result.store, body);
    defer walk.deinit();
    var ordinary_self_calls: usize = 0;
    var has_tail_transfer = false;
    while (try walk.next()) |id| {
        const stmt = result.store.getCFStmt(id);
        if (stmt == .assign_call) {
            const call = stmt.assign_call;
            if (call.proc == loop) {
                if (result.store.stmtRowOrDefault(call.extra).frame_call != .ordinary) {
                    has_tail_transfer = true;
                } else ordinary_self_calls += 1;
            }
        } else if (stmt == .join and try containsJumpTo(&result.store, stmt.join.body, stmt.join.id)) {
            has_tail_transfer = true;
        }
    }
    try std.testing.expectEqual(@as(usize, 0), ordinary_self_calls);
    try std.testing.expect(has_tail_transfer);
}

test "issue 13364: ARC publishes storage plans for forwarding and mixed tail groups" {
    const allocator = std.testing.allocator;
    const source =
        \\keep : a, U64 -> a
        \\keep = |x, n| if n == 0 x else back(x, n - 1)
        \\back : a, U64 -> a
        \\back = |x, n| if n == 0 x else keep(x, n - 1)
        \\relay : a, U64 -> a where [a.plus : a, a -> a]
        \\relay = |x, n| if n == 0 x else double(x, n - 1)
        \\double : a, U64 -> a where [a.plus : a, a -> a]
        \\double = |x, n| if n == 0 x else relay(x + x, n - 1)
        \\main : U64 -> U64
        \\main = |n| keep(relay(1.U64, n), n)
    ;
    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{ .specialization_strategy = .boxy });
    defer lowered.deinit(allocator);
    const result = &lowered.lowered.lir_result;
    for ([_][]const u8{ "keep", "back", "relay", "double" }, [_]LIR.FrameCall{ .forward, .forward, .transfer, .relocate }) |name, plan| {
        const procs = try procsNamed(allocator, result, name);
        defer allocator.free(procs);
        try std.testing.expect(procs.len != 0);
        for (procs) |proc_id| {
            const proc = result.store.getProcSpec(proc_id);
            try std.testing.expectEqual(plan != .forward, proc.takesTailCarry());
            var walk = try lir.BodyClone.ReachableStmts.init(&result.store, proc.body.get().?);
            defer walk.deinit();
            var edges: usize = 0;
            while (try walk.next()) |id| {
                const stmt = result.store.getCFStmt(id);
                if (stmt != .assign_call) continue;
                const actual = result.store.stmtRowOrDefault(stmt.assign_call.extra).frame_call;
                if (actual == .ordinary) continue;
                try std.testing.expectEqual(plan, actual);
                edges += 1;
            }
            try std.testing.expectEqual(@as(usize, 1), edges);
        }
    }
}

test "issue 13228: boxy tail calls when the base case returns Ok of a record" {
    try expectBoundedCountLoop(.boxy, true);
}

test "issue 13228: specialized count loop uses bounded stack" {
    try expectBoundedCountLoop(.lss, true);
}

test "issue 13228: boxy count loop uses bounded stack with Ok outside" {
    try expectBoundedCountLoop(.boxy, false);
}

test "tail-call lowering preserves owning argument permutations" {
    const allocator = std.testing.allocator;
    const source =
        \\walk : List(U64), List(U64), U64 -> List(U64)
        \\walk = |a, b, n| if n == 0 { a } else { walk(b, a, n - 1) }
        \\main : U64 -> U64
        \\main = |count| List.len(walk(List.repeat(1, count), List.repeat(2, count + 1), 2001))
    ;
    for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
        var lowered = try lowerModule(allocator, source, inline_mode);
        defer lowered.deinit(allocator);
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        {
            const result = &lowered.lowered.lir_result;
            var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
            defer static_strings.deinit();
            var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
            defer interpreter.deinit();
            var count: u64 = 5;
            const evaluated = try interpreter.eval(.{
                .proc_id = try rootProc(&lowered.lowered),
                .arg_layouts = &.{.u64},
                .arg_ptr = @ptrCast(&count),
            });
            try std.testing.expectEqual(@as(u64, 6), evaluated.value.read(u64));
        }
        try runtime_env.checkForLeaks();
    }
}

test "tail-call transfers preserve owning cycles and duplicated sources" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { source: []const u8, expected: u64 }{
        .{
            .source =
            \\walk : List(U64), List(U64), List(U64), U64 -> { a: List(U64), b: List(U64), c: List(U64) }
            \\walk = |a, b, c, n| {
            \\    if n == 0 { { a, b, c } }
            \\    else if n % 2 == 0 { walk(b, c, a, n - 1) }
            \\    else { walk(b, List.append(a, 0), b, n - 1) }
            \\}
            \\main : U64 -> U64
            \\main = |count| {
            \\    result = walk(List.repeat(1, count), List.repeat(2, count + 1), List.repeat(3, count + 2), 2001)
            \\    List.len(result.a) + 10 * List.len(result.b) + 100 * List.len(result.c)
            \\}
            ,
            .expected = 10666,
        },
        .{
            .source =
            \\walk : List(U64), List(U64), List(U64), List(U64), U64 -> { a: List(U64), b: List(U64), c: List(U64), d: List(U64) }
            \\walk = |a, b, c, d, n| {
            \\    if n == 0 { { a, b, c, d } }
            \\    else { walk(b, a, d, c, n - 1) }
            \\}
            \\main : U64 -> U64
            \\main = |count| {
            \\    result = walk(List.repeat(1, count), List.repeat(2, count + 1), List.repeat(3, count + 2), List.repeat(4, count + 3), 2001)
            \\    List.len(result.a) + 10 * List.len(result.b) + 100 * List.len(result.c) + 1000 * List.len(result.d)
            \\}
            ,
            .expected = 7856,
        },
    };
    for (cases) |case| {
        for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
            var lowered = try lowerModule(allocator, case.source, inline_mode);
            defer lowered.deinit(allocator);
            var runtime_env = eval.RuntimeHostEnv.init(allocator);
            defer runtime_env.deinit();
            {
                const result = &lowered.lowered.lir_result;
                var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
                defer static_strings.deinit();
                var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
                defer interpreter.deinit();
                var count: u64 = 5;
                const evaluated = try interpreter.eval(.{
                    .proc_id = try rootProc(&lowered.lowered),
                    .arg_layouts = &.{.u64},
                    .arg_ptr = @ptrCast(&count),
                });
                try std.testing.expectEqual(case.expected, evaluated.value.read(u64));
            }
            try runtime_env.checkForLeaks();
        }
    }
}

test "issue 11291 boxy imported nominal forwarding executes with exact backing descriptors" {
    const allocator = std.testing.allocator;
    const container_module =
        \\Container(a) := { items: List(a) }.{
        \\    to_list : Container(a) -> List(a)
        \\    to_list = |value| to_list_help(value)
        \\}
        \\to_list_help : Container(a) -> List(a)
        \\to_list_help = |{ items }| items
    ;
    const source =
        \\import Container
        \\value : Container(U8)
        \\value = { items: Str.to_utf8("xyz") }
        \\main = Container.to_list(value)
    ;
    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .module,
        source,
        &.{.{ .name = "Container", .source = container_module }},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        .boxy,
    );
    defer compiled.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("[120, 121, 122]", output);
}

test "issue 11376: mixed-width products survive Boxy boundaries and copy-on-write" {
    const allocator = std.testing.allocator;
    const source =
        \\Pair := { a: U8, z: U64 }
        \\xs = List.repeat(Pair.{ a: 3, z: 42 }, 2)
        \\identity : a -> a
        \\identity = |x| x
        \\main : U64 -> U64
        \\main = |i| {
        \\    ys = identity(xs).set(i, Pair.{ a: 9, z: 77 }) ?? []
        \\    x = xs.get(i) ?? Pair.{ a: 0, z: 0 }
        \\    y = ys.get(i) ?? Pair.{ a: 0, z: 0 }
        \\    x.a.to_u64() + x.z + y.a.to_u64() + y.z
        \\}
    ;
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var lowered = try lowerModuleWithOptions(allocator, source, .none, .{ .specialization_strategy = strategy });
        defer lowered.deinit(allocator);
        const result = &lowered.lowered.lir_result;
        var found_packed_local = false;
        // Verify the product itself, not an incidental descriptor byte string:
        // descriptors may live in the static image rather than inline literals.
        for (result.store.getLocals()) |local| {
            const layout = result.layouts.getLayout(local.layout_idx);
            if (layout.tag != .struct_) continue;
            const info = result.layouts.getStructInfo(layout);
            if (info.fields.len != 2) continue;
            const first = info.fields.get(0).layout;
            const second = info.fields.get(1).layout;
            if ((first == .u8 and second == .u64) or (first == .u64 and second == .u8)) {
                try std.testing.expectEqual(@as(u32, 16), info.size());
                found_packed_local = true;
            }
        }
        try std.testing.expect(found_packed_local);
        // The product's packing metadata and the shared list live in the
        // frozen image, not a two-byte LIR literal. Execute that image through
        // both strategies and verify the original shared list stays unchanged.
        try std.testing.expect(result.static_data_values.items.len != 0);
        try std.testing.expect(lowered.lowered.frozen_static_data.?.exports.len != 0);
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        {
            var static_data = try FrozenStaticData.init(allocator, &lowered.lowered);
            defer static_data.deinit();
            // The top-level list is now a frozen value, not a bytes_literal
            // instruction. Pin the two packed, padded Pair elements themselves
            // before checking that runtime copy-on-write leaves them unchanged.
            var found_packed = false;
            for (result.static_data_values.items, 0..) |slot, slot_index| {
                const slot_layout = result.layouts.getLayout(slot.layout_idx);
                if (slot_layout.tag != .list) continue;
                const element = result.layouts.getListInfo(slot_layout);
                if (element.elem_layout.tag != .struct_) continue;
                const struct_idx = element.elem_layout.getStruct().idx;
                if (result.layouts.getStructData(struct_idx).fields.count != 2) continue;
                if (result.layouts.getStructFieldLayoutByOriginalIndex(struct_idx, 0) != .u8 or
                    result.layouts.getStructFieldLayoutByOriginalIndex(struct_idx, 1) != .u64) continue;
                const address = static_data.data.?.addresses[slot_index];
                const list = (eval.Value{ .ptr = @ptrFromInt(address) }).read(@import("builtins").list.RocList);
                try std.testing.expectEqual(@as(usize, 2), list.length);
                try std.testing.expectEqual(@as(u32, 16), element.elem_size);
                const a_offset = result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 0);
                const z_offset = result.layouts.getStructFieldOffsetByOriginalIndex(struct_idx, 1);
                try std.testing.expect(a_offset < element.elem_size and z_offset + @sizeOf(u64) <= element.elem_size);
                try std.testing.expect(a_offset < z_offset or a_offset >= z_offset + @sizeOf(u64));
                for (0..list.length) |index| {
                    const pair = eval.Value{ .ptr = list.bytes.? + index * element.elem_size };
                    try std.testing.expectEqual(@as(u8, 3), pair.offset(a_offset).read(u8));
                    try std.testing.expectEqual(@as(u64, 42), pair.offset(z_offset).read(u64));
                }
                found_packed = true;
            }
            try std.testing.expect(found_packed);
            var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
            defer static_strings.deinit();
            var interpreter = try eval.Interpreter.init(
                allocator,
                &result.store,
                &result.layouts,
                static_strings.view(),
                runtime_env.get_ops(),
            );
            defer interpreter.deinit();
            static_data.install(&interpreter);
            // Cover both elements and the bounds failure without depending
            // on whether the constant list is a literal or frozen data.
            for ([_]u64{ 131, 131, 0 }, 0..) |expected, position| {
                var index: u64 = @intCast(position);
                const evaluated = try interpreter.eval(.{
                    .proc_id = try rootProc(&lowered.lowered),
                    .arg_layouts = &.{.u64},
                    .arg_ptr = @ptrCast(&index),
                });
                try std.testing.expectEqual(expected, evaluated.value.read(u64));
            }
        }
        try runtime_env.checkForLeaks();
    }
}

/// A stored parser constant (`parse_stored = { Shape.parser_for(...) }`),
/// mirroring test/cli/ParserTopLevelStoredParser.roc without its module
/// header. This body is emitted in Phase B, behind the graph freeze; no
/// snapshot anywhere carries lowered output, so the Monotype footprint below
/// is the gate that the deferred body is the same body the eager restore used
/// to emit.
const stored_parser_gate_source =
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_, _, state|
    \\        match state {
    \\            Present(_) => Ok(TryField({ name: "foo", rest: state }))
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse_stored : State -> Try({ value : { foo : Str }, rest : State }, [FormatError])
    \\parse_stored = {
    \\    Shape : { foo : Str }
    \\    Shape.parser_for(Format.Default)
    \\}
    \\
    \\main : State -> Try({ value : { foo : Str }, rest : State }, [FormatError])
    \\main = |state| parse_stored(state)
;

test "stored codec restore emits the same Monotype shape from Phase B" {
    // The format-owned missing_field callback contributes one method body;
    // equal format errors propagate without generated row-injection branches.
    // Exact counts pin the complete sealed body, including its reservations,
    // so later changes cannot silently drop or duplicate generated operations.
    // Checked-cursor codec lowering routes stored restore through the root
    // `parse-shape-helper` def (+1 def, +5 exprs, +3 locals vs direct inline).
    const allocator = std.testing.allocator;
    const stats = try structuralJsonMonotypeStatsForSource(allocator, stored_parser_gate_source);
    try std.testing.expectEqual(@as(usize, 11), stats.functions);
    try std.testing.expectEqual(@as(usize, 13), stats.definitions);
    try std.testing.expectEqual(@as(usize, 510), stats.expressions);
    try std.testing.expectEqual(@as(usize, 126), stats.locals);
    try std.testing.expectEqual(@as(u64, 16), stats.template_misses);
    try std.testing.expectEqual(@as(u64, 0), stats.nested_misses);
}

/// `stored_parser_gate_source` over a shape whose field KIND is decided at the
/// freeze (`bar ?: Str`). This program panicked while the restore was still
/// eager ("resolved Monotype view requested for an unresolved instantiation
/// node"), so it has no earlier baseline: its numbers are Phase-B emission's
/// own, pinned as a regression gate rather than as an equivalence gate. It is
/// the case the two-phase restore exists for.
const stored_parser_optional_gate_source =
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_, _, state|
    \\        match state {
    \\            Present(_) => Ok(TryField({ name: "foo", rest: state }))
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse_stored : State -> Try({ value : { foo : Str, bar ?: Str }, rest : State }, [FormatError])
    \\parse_stored = {
    \\    Shape : { foo : Str, bar ?: Str }
    \\    Shape.parser_for(Format.Default)
    \\}
    \\
    \\main : State -> Try({ value : { foo : Str, bar ?: Str }, rest : State }, [FormatError])
    \\main = |state| parse_stored(state)
;

/// A stored `encoder_for` constant over a shape with an optional field, the
/// encoder twin of `stored_parser_optional_gate_source`. Mirrors
/// test/cli/EncoderForTopLevelStoredOptionalField.roc without its module
/// header. `emitStoredEncoderForRuntimeBody` has no other counter gate.
const stored_encoder_optional_gate_source =
    \\Format := [Default].{
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name|
    \\        if Str.is_eq(name, "foo_bar") {
    \\            "foo-bar"
    \\        } else {
    \\            name
    \\        }
    \\
    \\    encode_record : List(Str), U64, (List(Str), (List(Str), Str, (List(Str) -> Try(List(Str), [])) -> Try(List(Str), [])) -> Try(List(Str), [])) -> Try(List(Str), [])
    \\    encode_record = |state, _, write_fields| {
    \\        started = List.append(state, "record")
    \\        finished = write_fields(
    \\            started,
    \\            |field_state, name, write_value| write_value(List.append(field_state, name)),
    \\        )?
    \\        Ok(List.append(finished, "end"))
    \\    }
    \\
    \\    encode_str : Str, List(Str) -> Try(List(Str), [])
    \\    encode_str = |value, state| Ok(List.append(state, value))
    \\
    \\    encode_u64 : U64, List(Str) -> Try(List(Str), [])
    \\    encode_u64 = |value, state| Ok(List.append(state, value.to_str()))
    \\}
    \\
    \\Value : { count : U64, foo_bar : Str, note ?: Str }
    \\
    \\value : Value
    \\value = { count: 7, foo_bar: "abc" }
    \\
    \\encoder_for_value : value -> (value, List(Str) -> Try(List(Str), []))
    \\    where [
    \\        value.encoder_for : Format -> (value, List(Str) -> Try(List(Str), [])),
    \\    ]
    \\encoder_for_value = |_| {
    \\    Shape : value
    \\    Shape.encoder_for(Format.Default)
    \\}
    \\
    \\encode_stored : Value, List(Str) -> Try(List(Str), [])
    \\encode_stored = encoder_for_value(value)
    \\
    \\main : List(Str) -> Try(List(Str), [])
    \\main = |state| encode_stored(value, state)
;

test "stored parser restore lowers a shape with an optional field" {
    // Optional fields add presence handling but no second missing_field
    // specialization. This shares the required-record gate's method counts
    // while pinning the optional field's complete generated operations.
    // Checked-cursor codec lowering routes stored restore through the root
    // `parse-shape-helper` def (+1 def, +7 exprs, +4 locals vs direct inline).
    const allocator = std.testing.allocator;
    const stats = try structuralJsonMonotypeStatsForSource(allocator, stored_parser_optional_gate_source);
    try std.testing.expectEqual(@as(usize, 11), stats.functions);
    try std.testing.expectEqual(@as(usize, 13), stats.definitions);
    try std.testing.expectEqual(@as(usize, 622), stats.expressions);
    try std.testing.expectEqual(@as(usize, 149), stats.locals);
    try std.testing.expectEqual(@as(u64, 16), stats.template_misses);
    try std.testing.expectEqual(@as(u64, 0), stats.nested_misses);
}

test "stored encoder_for restore lowers a shape with an optional field" {
    // Stored encoder restoration retains each generated writer's codec plan.
    // The container and scalar format methods must share their List.append,
    // list_append_unsafe, and list_reserve_for_append specializations;
    // an enclosing codec contract must not split those ordinary helpers.
    // Checked-cursor codec lowering routes encoder roots through `.helper_call`
    // (`+2` defs, `+22` exprs, `+12` locals for encoder_for_value + restore).
    const allocator = std.testing.allocator;
    const stats = try structuralJsonMonotypeStatsForSource(allocator, stored_encoder_optional_gate_source);
    // Pin specialization, not expression/local bookkeeping within a worker.
    try std.testing.expectEqual(@as(usize, 23), stats.functions);
    try std.testing.expectEqual(@as(usize, 18), stats.definitions);
    // Each of the two restored Values keeps its source static-data candidate,
    // active-binding reservation, and deferred-use reservation. These six
    // graph slots do not add helper workers; the counts above and below pin
    // sharing. A restored Value is its stored image, one static datum.
    try std.testing.expectEqual(@as(usize, 228), stats.expressions);
    try std.testing.expectEqual(@as(usize, 6), stats.static_candidates);
    try std.testing.expectEqual(@as(usize, 83), stats.locals);
    try std.testing.expectEqual(@as(u64, 18), stats.template_misses);
    try std.testing.expectEqual(@as(u64, 1), stats.nested_misses);
}

test "issue 11470: tagged shared error composition executes in both strategies" {
    const allocator = std.testing.allocator;
    // The helper selects a procedure root, so give it a lambda rather than a value alias.
    const source = @import("issue_11470_source.zig").source ++ "\nmain = |mode| run(mode)\n";
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var lowered = try lowerModuleWithOptions(allocator, source, .none, .{
            .specialization_strategy = strategy,
        });
        defer lowered.deinit(allocator);
        const result = &lowered.lowered.lir_result;
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        {
            var static_data = try FrozenStaticData.init(allocator, &lowered.lowered);
            defer static_data.deinit();
            var interpreter = try eval.Interpreter.init(
                allocator,
                &result.store,
                &result.layouts,
                static_strings.view(),
                runtime_env.get_ops(),
            );
            defer interpreter.deinit();
            static_data.install(&interpreter);
            for ([_]u64{ 40, 1, 2, 3, 4 }, 0..) |expected, mode| {
                var argument: u64 = @intCast(mode);
                const evaluated = try interpreter.eval(.{
                    .proc_id = try rootProc(&lowered.lowered),
                    .arg_layouts = &.{.u64},
                    .arg_ptr = @ptrCast(&argument),
                });
                try std.testing.expectEqual(expected, evaluated.value.read(u64));
            }
        }
        try runtime_env.checkForLeaks();
    }
}

/// Lowers `source` under `strategy`, requiring checking to have recorded a row
/// coercion in it (design.md "Row Subsumption"), so the lowering under test
/// inserts the coercion.
fn lowerRowCoercion(allocator: Allocator, source: []const u8, strategy: base.SpecializationStrategy) TestError!LoweredSource {
    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{
        .specialization_strategy = strategy,
    });
    errdefer lowered.deinit(allocator);
    try std.testing.expect(lowered.resources.checked_artifact.moduleEnvConst().row_coerced_results.items().len != 0);
    return lowered;
}

fn expectRowCoercionResults(source: []const u8, expectations: []const [2]u64) (TestError || eval.Interpreter.Error || eval.RuntimeHostEnv.LeakError)!void {
    const allocator = std.testing.allocator;
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var lowered = try lowerRowCoercion(allocator, source, strategy);
        defer lowered.deinit(allocator);
        const result = &lowered.lowered.lir_result;
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        {
            var static_data = try FrozenStaticData.init(allocator, &lowered.lowered);
            defer static_data.deinit();
            var interpreter = try eval.Interpreter.init(
                allocator,
                &result.store,
                &result.layouts,
                static_strings.view(),
                runtime_env.get_ops(),
            );
            defer interpreter.deinit();
            static_data.install(&interpreter);
            for (expectations) |expectation| {
                var argument: u64 = expectation[0];
                const evaluated = try interpreter.eval(.{
                    .proc_id = try rootProc(&lowered.lowered),
                    .arg_layouts = &.{.u64},
                    .arg_ptr = @ptrCast(&argument),
                });
                try std.testing.expectEqual(expectation[1], evaluated.value.read(u64));
            }
        }
        try runtime_env.checkForLeaks();
    }
}

test "row coercion: a closed tag row joins a wider row in both strategies" {
    // `[B, C]` has two variants, and every variant changes index once the
    // rows join: B is 0 in `[B, C]` alone and 1 in `[A, B, C]`. The join
    // gives `x` and its constructor sites the joined numbering; a lowering
    // that numbered the value by `[B, C]` alone and read it at `[A, B, C]`
    // would read B as A (1) and C as B (2).
    try expectRowCoercionResults(
        \\widen : [B, C] -> [A, B, C]
        \\widen = |x| x
        \\
        \\main : U64 -> U64
        \\main = |mode| match widen(if mode == 0 { B } else { C }) {
        \\    A => 1
        \\    B => 2
        \\    C => 3
        \\}
    , &.{ .{ 0, 2 }, .{ 1, 3 } });
}

test "row coercion: an error row in a payload joins while the ok payload is unchanged" {
    // The coercion reaches the `Err` payload of the result row: `[E2, E3]`
    // joins `[E1, E2, E3]` while the `Ok` payload is unchanged. A row in an
    // argument of a named type such as `Try` is outside the coercion's reach.
    try expectRowCoercionResults(
        \\widen : [Ok(U8), Err([E2, E3])] -> [Ok(U8), Err([E1, E2, E3])]
        \\widen = |x| x
        \\
        \\main : U64 -> U64
        \\main = |mode| match widen(if mode == 0 { Err(E2) } else if mode == 1 { Err(E3) } else { Ok(7) }) {
        \\    Ok(_) => 0
        \\    Err(E1) => 1
        \\    Err(E2) => 2
        \\    Err(E3) => 3
        \\}
    , &.{ .{ 0, 2 }, .{ 1, 3 }, .{ 2, 0 } });
}

/// Lowers `source` under both specialization strategies, requiring a recorded
/// row coercion, and checks that `main(0)` crashes with `expected_message`
/// without leaking.
fn expectRowCoercionCrash(source: []const u8, expected_message: []const u8) (TestError || eval.Interpreter.Error || eval.RuntimeHostEnv.LeakError)!void {
    const allocator = std.testing.allocator;
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var lowered = try lowerRowCoercion(allocator, source, strategy);
        defer lowered.deinit(allocator);
        const result = &lowered.lowered.lir_result;
        var runtime_env = eval.RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        {
            var static_data = try FrozenStaticData.init(allocator, &lowered.lowered);
            defer static_data.deinit();
            var interpreter = try eval.Interpreter.init(
                allocator,
                &result.store,
                &result.layouts,
                static_strings.view(),
                runtime_env.get_ops(),
            );
            defer interpreter.deinit();
            static_data.install(&interpreter);
            var argument: u64 = 0;
            if (interpreter.eval(.{
                .proc_id = try rootProc(&lowered.lowered),
                .arg_layouts = &.{.u64},
                .arg_ptr = @ptrCast(&argument),
            })) |_| {
                return error.TestUnexpectedResult;
            } else |err| {
                try std.testing.expectEqual(error.Crash, err);
                try std.testing.expectEqualStrings(expected_message, interpreter.getCrashMessage());
            }
        }
        try runtime_env.checkForLeaks();
    }
}

test "row coercion: a refcounted Str payload moves through the join without leaking" {
    // The Str is built at runtime and is long enough for heap storage, so ARC
    // over the value's move into the destination actually runs.
    try expectRowCoercionResults(
        \\widen : [Ok(Str), Err(U64)] -> [Bad, Ok(Str), Err(U64)]
        \\widen = |x| x
        \\
        \\main : U64 -> U64
        \\main = |mode| match widen(if mode == 0 { Ok("heap allocated string payload number ${mode.to_str()}") } else { Err(mode) }) {
        \\    Bad => 0
        \\    Ok(s) => s.count_utf8_bytes()
        \\    Err(n) => n + 100
        \\}
    , &.{ .{ 0, 38 }, .{ 1, 101 } });
}

test "row coercion: a refcounted List payload moves through the join without leaking" {
    try expectRowCoercionResults(
        \\widen : [Some(List(U64)), Empty] -> [Bad, Some(List(U64)), Empty]
        \\widen = |x| x
        \\
        \\main : U64 -> U64
        \\main = |mode| match widen(if mode == 0 { Some([mode, mode + 1, mode + 2]) } else { Empty }) {
        \\    Bad => 0
        \\    Some(l) => l.len()
        \\    Empty => 7
        \\}
    , &.{ .{ 0, 3 }, .{ 1, 7 } });
}

test "row coercion: a row directly in a tag payload joins too" {
    // Inside the declared reach: the inner `[B, C]` joins `[A, B, C]` (every
    // inner variant changes index) while the outer row gains `Bad` (every
    // outer variant changes index).
    try expectRowCoercionResults(
        \\widen : [Ok([B, C]), Err] -> [Bad, Ok([A, B, C]), Err]
        \\widen = |x| x
        \\
        \\main : U64 -> U64
        \\main = |mode| match widen(if mode == 0 { Ok(B) } else if mode == 1 { Ok(C) } else { Err }) {
        \\    Bad => 0
        \\    Ok(A) => 1
        \\    Ok(B) => 2
        \\    Ok(C) => 3
        \\    Err => 4
        \\}
    , &.{ .{ 0, 2 }, .{ 1, 3 }, .{ 2, 4 } });
}

test "row coercion: a generic payload crosses the join" {
    // `widen` is generic in its `Ok` payload and is used at Str and U64, so
    // `.boxy` lowers it once with a descriptor-carried payload.
    try expectRowCoercionResults(
        \\widen : [Ok(a), Err([E2, E3])] -> [Ok(a), Err([E1, E2, E3])]
        \\widen = |x| x
        \\
        \\main : U64 -> U64
        \\main = |mode| {
        \\    text = match widen(if mode == 0 { Err(E2) } else if mode == 1 { Err(E3) } else { Ok("generic payload string long enough ${mode.to_str()}") }) {
        \\        Ok(s) => s.count_utf8_bytes()
        \\        Err(E1) => 1
        \\        Err(E2) => 2
        \\        Err(E3) => 3
        \\    }
        \\    number = match widen(Ok(mode)) {
        \\        Ok(n) => n * 1000
        \\        Err(_) => 0
        \\    }
        \\    text + number
        \\}
    , &.{ .{ 0, 2 }, .{ 1, 1003 }, .{ 2, 2036 } });
}

test "row coercion: a coercion in a local function inside a body" {
    try expectRowCoercionResults(
        \\classify : [A, B, C] -> U64
        \\classify = |v| match v {
        \\    A => 1
        \\    B => 2
        \\    C => 3
        \\}
        \\
        \\main : U64 -> U64
        \\main = |mode| {
        \\    widen : [B, C] -> [A, B, C]
        \\    widen = |x| x
        \\    v : [B, C]
        \\    v = if mode == 0 { B } else { C }
        \\    y = widen(v)
        \\    classify(y)
        \\}
    , &.{ .{ 0, 2 }, .{ 1, 3 } });
}

test "row coercion: a coercion in a branch in result position" {
    try expectRowCoercionResults(
        \\classify : [A, B, C] -> U64
        \\classify = |v| match v {
        \\    A => 1
        \\    B => 2
        \\    C => 3
        \\}
        \\
        \\pick : [B, C], Bool -> [A, B, C]
        \\pick = |v, first| if first { A } else { v }
        \\
        \\main : U64 -> U64
        \\main = |mode| {
        \\    v : [B, C]
        \\    v = if mode == 0 { B } else { C }
        \\    classify(pick(v, mode == 5))
        \\}
    , &.{ .{ 0, 2 }, .{ 1, 3 }, .{ 5, 1 } });
}

test "row coercion: a statically divergent child crashes" {
    // The coerced call's argument is a `crash`, so the coercion diverges and
    // is lowered by the divergent paths; the runtime result is the crash.
    // The callback is a top-level function, so no caller holds an allocation
    // when the callee crashes: a crash is fatal and releases nothing its
    // callers own, so a closure value `.boxy` allocated in `main` would still
    // be live.
    try expectRowCoercionCrash(
        \\pick : U64 -> [B, C]
        \\pick = |n| if n == 0 { B } else { C }
        \\
        \\widen : (U64 -> [B, C]), U64 -> [A, B, C]
        \\widen = |f, _n| f(crash "row coercion child crashed")
        \\
        \\main : U64 -> U64
        \\main = |mode| match widen(pick, mode) {
        \\    A => 1
        \\    B => 2
        \\    C => 3
        \\}
    , "row coercion child crashed");
}

test "row coercion: a child that crashes at runtime crashes" {
    // A callback parameter's result row is closed, so the call is the coerced
    // child, and it crashes when evaluated.
    try expectRowCoercionCrash(
        \\fail : U64 -> [B, C]
        \\fail = |_n| crash "row coercion callee crashed"
        \\
        \\widen : (U64 -> [B, C]), U64 -> [A, B, C]
        \\widen = |f, n| f(n)
        \\
        \\main : U64 -> U64
        \\main = |mode| match widen(fail, mode) {
        \\    A => 1
        \\    B => 2
        \\    C => 3
        \\}
    , "row coercion callee crashed");
}

/// Every statement reachable from `proc`'s body, in walk order.
fn procStmts(
    allocator: Allocator,
    store: *const lir.LirStore,
    proc: LIR.LirProcSpecId,
) TestError![]LIR.CFStmtId {
    var out = std.ArrayList(LIR.CFStmtId).empty;
    errdefer out.deinit(allocator);
    var work = std.ArrayList(LIR.CFStmtId).empty;
    defer work.deinit(allocator);
    var seen = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer seen.deinit();
    try work.append(allocator, store.getProcSpecImmediate(proc).body.get() orelse return error.MissingProcSpec);
    while (work.pop()) |stmt_id| {
        if ((try seen.getOrPut(stmt_id)).found_existing) continue;
        try lir.BodyClone.appendSuccessors(store, &work, stmt_id, allocator);
        try out.append(allocator, stmt_id);
    }
    return out.toOwnedSlice(allocator);
}

test "provenance: TRMC statements state their kind at the site they rewrite" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\LinkedList := [Nil, Cons(I64, LinkedList)]
        \\
        \\repeat : I64, I64 -> LinkedList
        \\repeat = |value, n|
        \\    if n <= 0.I64
        \\        LinkedList.Nil
        \\    else
        \\        LinkedList.Cons(value, repeat(value, n - 1))
        \\
        \\main = repeat(7.I64, 3.I64)
    , .none);
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    const repeat = try rootDirectCallTarget(allocator, &lowered_source.lowered);
    try std.testing.expectEqual(LIR.TailTransform.trmc, store.getProcSpecImmediate(repeat).tail_transform);

    const stmts = try procStmts(allocator, store, repeat);
    defer allocator.free(stmts);

    // The loop join TRMC wraps around the body sits at the procedure body.
    const entry = store.getProcSpecImmediate(repeat).body.get().?;
    try std.testing.expect(store.getCFStmtImmediate(entry).* == .join);
    try std.testing.expect(store.stmtOriginKind(entry) == .trmc);
    try std.testing.expectEqual(@as(u32, 5), store.stmtLoc(entry).line);

    var trmc_count: usize = 0;
    var recursive_site_loop_backs: usize = 0;
    for (stmts) |stmt_id| {
        const kind = store.stmtOriginKind(stmt_id);
        const loc = store.stmtLoc(stmt_id);
        // Nothing in a user procedure is anonymous scaffolding, and every
        // statement, including the ones TRMC created, names a line of
        // `repeat` (lines 5-8).
        try std.testing.expect(kind != .scaffold);
        try std.testing.expect(loc.hasLocation());
        try std.testing.expect(loc.line >= 5 and loc.line <= 8);
        if (kind != .trmc) continue;
        trmc_count += 1;
        // The loop-back that replaces the recursive call carries the
        // recursive call's location, not the procedure's.
        if (store.getCFStmtImmediate(stmt_id).* == .jump and loc.line == 8) recursive_site_loop_backs += 1;
    }
    try std.testing.expect(trmc_count > 0);
    try std.testing.expectEqual(@as(usize, 1), recursive_site_loop_backs);
}

test "provenance: ARC RC statements state their subject, reason, and deciding location" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\pair : List(Str), Str -> List(Str)
        \\pair = |xs, s|
        \\    xs.append(s).append(s)
        \\
        \\main = pair(["a"], "b").len()
    , .none);
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    const root = try rootProc(&lowered_source.lowered);
    const pair = try rootDirectCallTarget(allocator, &lowered_source.lowered);

    // Every RC statement in both procedures is ARC-inserted, names the local
    // it operates on, and carries the location of the statement whose
    // ownership decision produced it.
    var increfs: usize = 0;
    var decrefs: usize = 0;
    for ([_]LIR.LirProcSpecId{ root, pair }) |proc| {
        const stmts = try procStmts(allocator, store, proc);
        defer allocator.free(stmts);
        for (stmts) |stmt_id| {
            const kind = store.stmtOriginKind(stmt_id);
            switch (store.getCFStmtImmediate(stmt_id).*) {
                .incref => |rc| {
                    try std.testing.expect(kind == .arc_incref);
                    try std.testing.expectEqual(rc.value, kind.arc_incref.subject_local);
                    try std.testing.expect(store.stmtLoc(stmt_id).hasLocation());
                    increfs += 1;
                },
                .decref => |rc| {
                    try std.testing.expect(kind == .arc_decref);
                    try std.testing.expectEqual(rc.value, kind.arc_decref.subject_local);
                    try std.testing.expect(store.stmtLoc(stmt_id).hasLocation());
                    decrefs += 1;
                },
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .dyn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => try std.testing.expect(!kind.isArcInserted()),
            }
        }
    }
    try std.testing.expectEqual(@as(usize, 1), increfs);
    try std.testing.expectEqual(@as(usize, 1), decrefs);

    // `s` is appended twice: the first append aliases it while it stays live,
    // so ARC retains it at that append (line 3).
    const pair_stmts = try procStmts(allocator, store, pair);
    defer allocator.free(pair_stmts);
    for (pair_stmts) |stmt_id| {
        if (store.getCFStmtImmediate(stmt_id).* != .incref) continue;
        try std.testing.expectEqual(LIR.RcReason.alias_bind, store.stmtOriginKind(stmt_id).arc_incref.reason);
        try std.testing.expectEqual(@as(u32, 3), store.stmtLoc(stmt_id).line);
    }

    // The resulting list dies after `.len()` in `main` (line 5).
    const root_stmts = try procStmts(allocator, store, root);
    defer allocator.free(root_stmts);
    for (root_stmts) |stmt_id| {
        if (store.getCFStmtImmediate(stmt_id).* != .decref) continue;
        try std.testing.expectEqual(LIR.RcReason.dead_after_stmt, store.stmtOriginKind(stmt_id).arc_decref.reason);
        try std.testing.expectEqual(@as(u32, 5), store.stmtLoc(stmt_id).line);
    }
}

test "provenance: an overflow inside a TCE loop reports the overflowing line" {
    const allocator = std.testing.allocator;
    var lowered_source = try lowerModule(allocator,
        \\count : U8, U8 -> U8
        \\count = |n, acc|
        \\    if n == 0
        \\        acc
        \\    else
        \\        count(n - 1, acc + 100)
        \\
        \\main : U8
        \\main = count(3, 0)
    , .none);
    defer lowered_source.deinit(allocator);

    const store = &lowered_source.lowered.lir_result.store;
    const count = try rootDirectCallTarget(allocator, &lowered_source.lowered);
    try std.testing.expectEqual(LIR.TailTransform.tce, store.getProcSpecImmediate(count).tail_transform);

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    var static_strings = try eval.Interpreter.buildStaticStrings(allocator, store);
    defer static_strings.deinit();
    var interpreter = try eval.Interpreter.init(
        allocator,
        store,
        &lowered_source.lowered.lir_result.layouts,
        static_strings.view(),
        runtime_env.get_ops(),
    );
    defer interpreter.deinit();

    _ = interpreter.eval(.{ .proc_id = try rootProc(&lowered_source.lowered) }) catch |err| {
        try std.testing.expectEqual(error.Crash, err);
        const loc = interpreter.getFailedSourceLoc() orelse return error.TestUnexpectedResult;
        try std.testing.expectEqual(@as(u32, 6), loc.line);
        return;
    };
    return error.TestUnexpectedResult;
}

fn dictInsertLoopInterpreterPeakBytes(lowered: *const lir.CheckedPipeline.LoweredProgram, iterations: u64) (TestError || error{MemoryLeak})!usize {
    var runtime_env = eval.RuntimeHostEnv.init(std.testing.allocator);
    defer runtime_env.deinit();
    // The peak counts the bytes the interpreter asks for. Whether a growing
    // block resizes in place, or is copied while the old one is still held,
    // depends on the heap state earlier runs left behind, so no block grows
    // in place.
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    var peak_allocator = PeakAllocator{ .child = deterministic.allocator() };
    const allocator = peak_allocator.allocator();
    {
        const result = &lowered.lir_result;
        var static_data = try FrozenStaticData.init(allocator, lowered);
        defer static_data.deinit();
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        var interpreter = try eval.Interpreter.init(allocator, &result.store, &result.layouts, static_strings.view(), runtime_env.get_ops());
        defer interpreter.deinit();
        static_data.install(&interpreter);
        var n = iterations;
        const evaluated = try interpreter.eval(.{
            .proc_id = try rootProc(lowered),
            .arg_layouts = &.{.u64},
            .arg_ptr = @ptrCast(&n),
        });
        try std.testing.expectEqual(@as(u64, 4), evaluated.value.read(u64));
    }
    try runtime_env.checkForLeaks();
    try std.testing.expectEqual(@as(usize, 0), peak_allocator.current_bytes);
    return peak_allocator.peak_bytes;
}

test "issue 12290: interpreter memory does not grow with the number of loop iterations" {
    // The dict never holds more than four keys, so everything the loop keeps
    // alive is the same size after 50 iterations as after 5000. The
    // interpreter's own storage must be too: what one iteration's statements
    // compute is dead once the next iteration begins.
    const allocator = std.testing.allocator;
    const while_source =
        \\main : U64 -> U64
        \\main = |n| {
        \\    var $dict = Dict.empty()
        \\    var $i = 0
        \\    while $i < n {
        \\        $dict = $dict.insert($i % 4, $i)
        \\        $i = $i + 1
        \\    }
        \\    $dict.len()
        \\}
    ;
    const fold_source =
        \\main : U64 -> U64
        \\main = |n| {
        \\    keys = List.repeat(0, n).map_with_index(|_, i| i)
        \\    keys.fold(Dict.empty(), |dict, k| dict.insert(k % 4, k)).len()
        \\}
    ;
    for ([_][]const u8{ while_source, fold_source }) |source| {
        for ([_]lir.CheckedPipeline.InlineMode{ .none, .wrappers }) |inline_mode| {
            var lowered = try lowerModule(allocator, source, inline_mode);
            defer lowered.deinit(allocator);
            const few = try dictInsertLoopInterpreterPeakBytes(&lowered.lowered, 50);
            const many = try dictInsertLoopInterpreterPeakBytes(&lowered.lowered, 5000);
            try std.testing.expectEqual(few, many);
        }
    }
}

fn expectIssue12491BlockLocalClosureChain(strategy: base.SpecializationStrategy) TestError!void {
    const allocator = std.testing.allocator;
    var compiled = try helpers.compileInspectedProgramForTargetWithBuiltin(
        allocator,
        std.testing.io,
        .expr,
        \\{
        \\    r = (((|n| (|id| (|x| id(x + n))))(1))(|y| y))(41)
        \\    r
        \\}
    ,
        &.{},
        .native,
        try sharedPrePublishedBuiltin(),
        null,
        strategy,
    );
    defer compiled.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), compiled.resources.checker.problems.problems.items.len);
    const output = try helpers.lirInterpreterInspectedStr(allocator, &compiled.lowered);
    defer allocator.free(output);
    try std.testing.expectEqualStrings("42.0", output);
}

test "issue 12491 nested closure chain bound to a block local lowers under lss" {
    // https://github.com/roc-lang/roc/issues/12491: the lambda returned by
    // `|n|` is that function's result, not a binding, so it takes no scheme
    // of its own and `id`'s result is the call's `Dec` all the way down.
    // Binding the chain's result to a block local evaluates to 42.0, the
    // same as the bare expression.
    try expectIssue12491BlockLocalClosureChain(.lss);
}

test "issue 12491 nested closure chain bound to a block local lowers under boxy" {
    try expectIssue12491BlockLocalClosureChain(.boxy);
}

/// The procedure template of `artifact` exported as `name`.
fn templateNamed(artifact: *const check.CheckedArtifact.CheckedModuleArtifact, name: []const u8) error{TestUnexpectedResult}!check.CheckedArtifact.CheckedProcedureTemplate {
    for (artifact.checked_procedure_templates.templates.items()) |template| {
        const export_name = artifact.canonical_names.procBase(template.proc_base).export_name.get() orelse continue;
        if (std.mem.eql(u8, artifact.canonical_names.exportNameText(export_name), name)) return template;
    }
    std.debug.print("no template named {s}\n", .{name});
    return error.TestUnexpectedResult;
}

/// The procedures of `result` whose debug name is `name`.
fn procsNamed(allocator: Allocator, result: *const lir.Program.Result, name: []const u8) Allocator.Error![]LIR.LirProcSpecId {
    var found: std.ArrayList(LIR.LirProcSpecId) = .empty;
    errdefer found.deinit(allocator);
    for (0..result.store.procSpecCount()) |index| {
        const id: LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
        const debug_name = result.store.procDebugName(id) orelse continue;
        if (std.mem.eql(u8, debug_name, name)) try found.append(allocator, id);
    }
    return try found.toOwnedSlice(allocator);
}

test "sealed result rows: an annotated result row is a static worker and widening converts" {
    // `parse` and `read` quantify a bounded row variable each (design.md
    // "Polarity"), which the checked artifact publishes as such and `.boxy`
    // seals (design.md "Sealed Result Rows"): neither worker takes a hidden
    // descriptor, and `load`, whose instantiations widen both results,
    // converts them through static conversion workers. `pass` quantifies a
    // named (rigid) extension, genuine row polymorphism, and keeps its
    // descriptor.
    const allocator = std.testing.allocator;
    const source =
        \\read : Str -> Try(Str, [NotFound])
        \\read = |path| if path == "missing" Err(NotFound) else Ok(path)
        \\
        \\parse : Str -> Try(U8, [InvalidU8])
        \\parse = |s| if s == "bad" Err(InvalidU8) else Ok(7)
        \\
        \\load : Str -> Try(U8, [NotFound, InvalidU8])
        \\load = |path| {
        \\    text = read(path)?
        \\    parse(text)
        \\}
        \\
        \\pass : [A, ..r] -> [A, ..r]
        \\pass = |x| x
        \\
        \\main : U64 -> U64
        \\main = |mode| {
        \\    path = if mode == 0 "ok" else if mode == 1 "missing" else "bad"
        \\    base = match load(path) {
        \\        Ok(n) => n.to_u64()
        \\        Err(NotFound) => 100
        \\        Err(InvalidU8) => 200
        \\    }
        \\    match pass(if mode == 0 A else B) {
        \\        A => base
        \\        B => base + 1000
        \\    }
        \\}
    ;
    var lowered = try lowerModuleWithOptions(allocator, source, .none, .{ .specialization_strategy = .boxy });
    defer lowered.deinit(allocator);
    const artifact = &lowered.resources.checked_artifact;
    for ([_][]const u8{ "read", "parse" }) |name| {
        const template = try templateNamed(artifact, name);
        const scheme_vars = artifact.checked_procedure_templates.scheme_vars_pool.items()[template.scheme_vars.start..][0..template.scheme_vars.len];
        try std.testing.expectEqual(@as(usize, 1), scheme_vars.len);
        const payload = artifact.checked_types.payload(scheme_vars[0]);
        try std.testing.expect(payload == .flex);
        try std.testing.expect(payload.flex.row_tail == .bounded);
        try std.testing.expectEqual(check.CheckedArtifact.RowDefault.empty_tag_union, payload.flex.row_default.?);
    }
    {
        const template = try templateNamed(artifact, "pass");
        const scheme_vars = artifact.checked_procedure_templates.scheme_vars_pool.items()[template.scheme_vars.start..][0..template.scheme_vars.len];
        try std.testing.expectEqual(@as(usize, 1), scheme_vars.len);
        try std.testing.expect(artifact.checked_types.payload(scheme_vars[0]) == .rigid);
    }

    const result = &lowered.lowered.lir_result;
    for ([_][]const u8{ "read", "parse" }) |name| {
        const procs = try procsNamed(allocator, result, name);
        defer allocator.free(procs);
        try std.testing.expectEqual(@as(usize, 1), procs.len);
        // The explicit `Str` parameter and nothing hidden.
        try std.testing.expectEqual(@as(usize, 1), result.store.getLocalSpan(result.store.getProcSpec(procs[0]).args).len);
    }
    {
        const procs = try procsNamed(allocator, result, "pass");
        defer allocator.free(procs);
        try std.testing.expectEqual(@as(usize, 1), procs.len);
        const pass_spec = result.store.getProcSpec(procs[0]);
        // The explicit dynamic parameter and one type table. The row variable
        // and `[A, ..r]` descriptors are table entries, not separate arguments.
        const args = result.store.getLocalSpan(pass_spec.args);
        try std.testing.expectEqual(@as(usize, 2), args.len);
        try std.testing.expect(result.store.getLocal(GuardedList.at(args, 0)).dyn != null);
        try std.testing.expectEqual(.dynamic, result.layouts.getLayout(result.store.getLocal(GuardedList.at(args, 0)).layout_idx).tag);
        try std.testing.expectEqual(LayoutIdx.opaque_ptr, result.store.getLocal(GuardedList.at(args, 1)).layout_idx);
    }
    {
        const conversions = try procsNamed(allocator, result, "boxy.convert");
        defer allocator.free(conversions);
        try std.testing.expect(conversions.len >= 2);
        for (conversions) |proc| {
            const spec = result.store.getProcSpec(proc);
            try std.testing.expectEqual(@as(usize, 1), result.store.getLocalSpan(spec.args).len);
            try std.testing.expectEqual(LIR.EmissionUnit.module(0), spec.emission_unit);
        }
    }
    for ([_][]const u8{ "read", "parse", "load", "main" }) |name| {
        const procs = try procsNamed(allocator, result, name);
        defer allocator.free(procs);
        try std.testing.expectEqual(LIR.EmissionUnit.module(0), result.store.getProcSpec(procs[0]).emission_unit);
    }

    var runtime_env = eval.RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();
    {
        var static_data = try FrozenStaticData.init(allocator, &lowered.lowered);
        defer static_data.deinit();
        var static_strings = try eval.Interpreter.buildStaticStrings(allocator, &result.store);
        defer static_strings.deinit();
        var interpreter = try eval.Interpreter.init(
            allocator,
            &result.store,
            &result.layouts,
            static_strings.view(),
            runtime_env.get_ops(),
        );
        defer interpreter.deinit();
        static_data.install(&interpreter);
        for ([_][2]u64{ .{ 0, 7 }, .{ 1, 1100 }, .{ 2, 1200 } }) |expectation| {
            var argument: u64 = expectation[0];
            const evaluated = try interpreter.eval(.{
                .proc_id = try rootProc(&lowered.lowered),
                .arg_layouts = &.{.u64},
                .arg_ptr = @ptrCast(&argument),
            });
            try std.testing.expectEqual(expectation[1], evaluated.value.read(u64));
        }
    }
    try runtime_env.checkForLeaks();
}

// Lambda-set specialization over a user-declared iterator. `MyIter` is shaped
// like the builtin `Iter` (a record whose `step` closure returns the next item
// and the rest), but it is an ordinary nominal type: Monotype gives every
// `MyIter(I64)` occurrence one type and mints nothing for it, so these tests
// measure what Lambda Solved decides for a chain independently of iterator
// minting. Each program is measured twice: after the SpecConstr variant of
// inline mode `.none` (iterator fusion only), which leaves every adapter one
// function shared by its call sites, and after the `.wrappers` variant, which
// also clones functions per known call pattern.
//
// The nominal form (`:=`) is the measured one; the opaque form (`::`) solves
// and lowers the same way (see the opaque test).
//
// The adapters come in two forms. `next`-based adapters call one shared
// `MyIter.next`, as the builtin adapters call `Iter.next`, so every iterator
// value of the program reaches that one function. Direct adapters read
// `(iterator.step)()` themselves, so an iterator value reaches only the
// functions that consume it.

fn myIterDecl(comptime kind: []const u8, comptime advance: fn (comptime []const u8) []const u8) []const u8 {
    return "MyIter(item) " ++ kind ++ " { step : () -> [One({ item : item, rest : MyIter(item) }), Skip({ rest : MyIter(item) }), Done] }.{\n" ++
        \\    from_list : List(item) -> MyIter(item)
        \\    from_list = |list| MyIter.from_list_at(list, 0)
        \\
        \\    from_list_at : List(item), U64 -> MyIter(item)
        \\    from_list_at = |list, index|
        \\        MyIter.{
        \\            step: ||
        \\                match List.get(list, index) {
        \\                    Ok(item) => One({ item, rest: MyIter.from_list_at(list, index + 1) })
        \\                    Err(_) => Done
        \\                },
        \\        }
        \\
        \\    next : MyIter(item) -> [One({ item : item, rest : MyIter(item) }), Skip({ rest : MyIter(item) }), Done]
        \\    next = |iterator| (iterator.step)()
        \\
        \\    map : MyIter(a), (a -> b) -> MyIter(b)
        \\    map = |iterator, transform|
        \\        MyIter.{
        \\            step: ||
        \\
    ++ "                match " ++ advance("iterator") ++ " {\n" ++
        \\                    Done => Done
        \\                    Skip({ rest }) => Skip({ rest: MyIter.map(rest, transform) })
        \\                    One({ item, rest }) => One({ item: transform(item), rest: MyIter.map(rest, transform) })
        \\                },
        \\        }
        \\
        \\    keep_if : MyIter(a), (a -> Bool) -> MyIter(a)
        \\    keep_if = |iterator, predicate|
        \\        MyIter.{
        \\            step: ||
        \\
    ++ "                match " ++ advance("iterator") ++ " {\n" ++
        \\                    Done => Done
        \\                    Skip({ rest }) => Skip({ rest: MyIter.keep_if(rest, predicate) })
        \\                    One({ item, rest }) =>
        \\                        if predicate(item) {
        \\                            One({ item, rest: MyIter.keep_if(rest, predicate) })
        \\                        } else {
        \\                            Skip({ rest: MyIter.keep_if(rest, predicate) })
        \\                        }
        \\                },
        \\        }
        \\
        \\    fold : MyIter(a), acc, (acc, a -> acc) -> acc
        \\    fold = |iterator, init, step| {
        \\        var $state = init
        \\        var $rest = iterator
        \\        while Bool.True {
        \\
    ++ "            match " ++ advance("$rest") ++ " {\n" ++
        \\                Done => break
        \\                Skip({ rest }) => {
        \\                    $rest = rest
        \\                }
        \\                One({ item, rest }) => {
        \\                    $state = step($state, item)
        \\                    $rest = rest
        \\                }
        \\            }
        \\        }
        \\        $state
        \\    }
        \\}
        \\
        \\
    ;
}

fn advanceWithNext(comptime iterator: []const u8) []const u8 {
    return "MyIter.next(" ++ iterator ++ ")";
}

fn advanceDirectly(comptime iterator: []const u8) []const u8 {
    return "(" ++ iterator ++ ".step)()";
}

const my_iter_with_next = myIterDecl(":=", advanceWithNext);
const my_iter_direct = myIterDecl(":=", advanceDirectly);
const my_iter_opaque_with_next = myIterDecl("::", advanceWithNext);

/// What Lambda Solved decided for the callable slots a program's type tables
/// (function, local, expression and pattern types) reach.
const LambdaSetCensus = struct {
    /// Solved lambda-set classes holding two or more members.
    multi_member_sets: usize = 0,
    /// The largest member count of any solved lambda-set class.
    max_members: usize = 0,
    /// Lambda-set classes whose captured values contain a value of the same
    /// class, which layout can represent only through a recursion box.
    self_containing_sets: usize = 0,
};

/// Census of the program Lambda Solved produces for `source` when the lifted
/// program reaching it went through the SpecConstr variant `inline_mode`
/// selects in the pipeline: call-pattern cloning for `.wrappers`, iterator
/// fusion only for `.none`.
fn lambdaSolvedSetCensus(source: []const u8, inline_mode: lir.CheckedPipeline.InlineMode) TestError!LambdaSetCensus {
    return lambdaSolvedSetCensusInOrder(source, inline_mode, .binding_groups, null, null);
}

/// The program Lambda Solved produces for `resources` when the lifted
/// program reaching it went through the SpecConstr variant `inline_mode`
/// selects, solving bodies in `order`.
fn solveParsed(
    resources: *const helpers.ParsedResources,
    inline_mode: lir.CheckedPipeline.InlineMode,
    order: postcheck.LambdaSolved.Solve.BodyOrder,
) TestError!postcheck.LambdaSolved.Ast.Program {
    const allocator = std.testing.allocator;
    const import_count = resources.import_artifacts.len + if (resources.borrowed_builtin_artifact == null) @as(usize, 0) else 1;
    const import_views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, import_count);
    defer allocator.free(import_views);

    var view_index: usize = 0;
    if (resources.borrowed_builtin_artifact) |builtin_artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(builtin_artifact);
        view_index += 1;
    }
    for (resources.import_artifacts) |*artifact| {
        import_views[view_index] = check.CheckedArtifact.importedView(artifact);
        view_index += 1;
    }

    var mono = try postcheck.Monotype.Lower.run(
        allocator,
        .{
            .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
            .imports = import_views,
        },
        .{ .requests = resources.checked_artifact.root_requests.requests.items() },
        .{},
    );
    var mono_owned = true;
    errdefer if (mono_owned) mono.deinit();

    var lifted = try postcheck.MonotypeLifted.Lift.run(allocator, mono);
    mono_owned = false;
    mono = undefined;
    var lifted_owned = true;
    errdefer if (lifted_owned) lifted.deinit();

    if (inline_mode != .none) {
        var procedure_usage = try postcheck.MonotypeLifted.SpecConstr.runAndCollectProcedureUsage(allocator, &lifted, .all_calls);
        procedure_usage.deinit();
    }

    const solved = try postcheck.LambdaSolved.Solve.runInOrder(allocator, lifted, order);
    lifted_owned = false;
    lifted = undefined;
    return solved;
}

/// `lambdaSolvedSetCensus`, solving bodies in `order`. With `classes`, also
/// appends a description of how the solved lambda-set classes partition the
/// callable slots that the function and local types reach: a walk of those
/// types in a fixed order that numbers each class when it first meets it
/// and writes that number (and, the first time, the class's members) at
/// every meeting. Two solves with the same partition write the same words.
fn lambdaSolvedSetCensusInOrder(
    source: []const u8,
    inline_mode: lir.CheckedPipeline.InlineMode,
    order: postcheck.LambdaSolved.Solve.BodyOrder,
    classes: ?*std.ArrayList(u32),
    specialized: ?*postcheck.LambdaSolved.Instances.Census,
) TestError!LambdaSetCensus {
    const allocator = std.testing.allocator;
    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);

    var solved = try solveParsed(&resources, inline_mode, order);
    defer solved.deinit();
    if (specialized) |out| out.* = solved.instances.census;

    // The program's types as LIR lowering reads them: each type table read
    // under the global environment and under every further instance. A type
    // a further instance does not substitute reads as the global one.
    const Instances = postcheck.LambdaSolved.Instances;
    const Ref = Instances.Ref;
    const SolvedType = postcheck.LambdaSolved.Type;
    const types = solved.types.view();
    const env_count = solved.instances.instances.items.len;
    var census: LambdaSetCensus = .{};
    var visited: std.AutoHashMapUnmanaged(Ref, void) = .empty;
    defer visited.deinit(allocator);
    var pending: std.ArrayList(Ref) = .empty;
    defer pending.deinit(allocator);
    var members: std.ArrayList(Instances.ResolvedMember) = .empty;
    defer members.deinit(allocator);

    // Only the classes the program's type tables reach: a class no table
    // reaches is no value's representation.
    var reached: std.AutoHashMapUnmanaged(Ref, void) = .empty;
    defer reached.deinit(allocator);
    var sets: std.ArrayList(Ref) = .empty;
    defer sets.deinit(allocator);
    for (0..env_count) |env_index| {
        const env: Instances.Env = @fromBackingInt(@as(u32, @intCast(env_index)));
        for ([_][]const SolvedType.TypeVarId{ solved.fn_tys.items, solved.local_tys.items, solved.expr_tys.items, solved.pat_tys.items }) |table| {
            for (table) |ty| try pending.append(allocator, .{ .ty = ty, .env = env });
        }
    }
    while (pending.pop()) |next| {
        const root = Instances.resolve(&solved, next);
        if ((try reached.getOrPut(allocator, root)).found_existing) continue;
        const env = root.env;
        switch (types.get(root.ty)) {
            .record => |fields| for (types.fieldSpan(fields)) |field| {
                try pending.append(allocator, .{ .ty = field.ty, .env = env });
                if (field.value_ty.get()) |value_ty| try pending.append(allocator, .{ .ty = value_ty, .env = env });
            },
            .tuple => |items| for (types.span(items)) |item| try pending.append(allocator, .{ .ty = item, .env = env }),
            .tag_union => |tags| for (types.tagSpan(tags)) |tag| {
                for (types.span(tag.payloads)) |payload| try pending.append(allocator, .{ .ty = payload, .env = env });
            },
            .list, .box => |elem| try pending.append(allocator, .{ .ty = elem, .env = env }),
            .named => |named| {
                for (types.span(named.args)) |arg| try pending.append(allocator, .{ .ty = arg, .env = env });
                if (named.backing.get()) |backing| try pending.append(allocator, .{ .ty = backing.ty, .env = env });
            },
            .func => |func| {
                for (types.span(func.args)) |arg| try pending.append(allocator, .{ .ty = arg, .env = env });
                try pending.append(allocator, .{ .ty = func.callable, .env = env });
                try pending.append(allocator, .{ .ty = func.ret, .env = env });
            },
            .lambda_set => |set_members| {
                try sets.append(allocator, root);
                try Instances.canonicalMembers(allocator, &solved, set_members, env, &members);
                for (members.items) |member| {
                    for (types.captureSpan(member.captures)) |capture| try pending.append(allocator, .{ .ty = capture.ty, .env = member.captures_env });
                }
            },
            .erased => |erased| {
                try Instances.canonicalMembers(allocator, &solved, erased.members, env, &members);
                for (members.items) |member| {
                    for (types.captureSpan(member.captures)) |capture| try pending.append(allocator, .{ .ty = capture.ty, .env = member.captures_env });
                }
            },
            .link, .unbound, .primitive, .zst, .hole, .mono, .image => {},
        }
    }

    for (sets.items) |set| {
        try Instances.canonicalMembers(allocator, &solved, types.get(set.ty).lambda_set, set.env, &members);
        if (members.items.len >= 2) census.multi_member_sets += 1;
        census.max_members = @max(census.max_members, members.items.len);

        // Walk the runtime values a member's captures hold: a function value
        // holds its callable slot, never its argument or result types, and an
        // erased callable holds its captures behind a pointer.
        visited.clearRetainingCapacity();
        pending.clearRetainingCapacity();
        for (members.items) |member| {
            for (types.captureSpan(member.captures)) |capture| try pending.append(allocator, .{ .ty = capture.ty, .env = member.captures_env });
        }
        const contains_itself = while (pending.pop()) |next| {
            const root = Instances.resolve(&solved, next);
            if (std.meta.eql(root, set)) break true;
            if ((try visited.getOrPut(allocator, root)).found_existing) continue;
            const env = root.env;
            switch (types.get(root.ty)) {
                .record => |fields| for (types.fieldSpan(fields)) |field| try pending.append(allocator, .{ .ty = field.ty, .env = env }),
                .tuple => |items| for (types.span(items)) |item| try pending.append(allocator, .{ .ty = item, .env = env }),
                .tag_union => |tags| for (types.tagSpan(tags)) |tag| {
                    for (types.span(tag.payloads)) |payload| try pending.append(allocator, .{ .ty = payload, .env = env });
                },
                .list, .box => |elem| try pending.append(allocator, .{ .ty = elem, .env = env }),
                .named => |named| if (named.backing.get()) |backing| {
                    try pending.append(allocator, .{ .ty = backing.ty, .env = env });
                } else {
                    for (types.span(named.args)) |arg| try pending.append(allocator, .{ .ty = arg, .env = env });
                },
                .func => |func| try pending.append(allocator, .{ .ty = func.callable, .env = env }),
                .lambda_set => |inner| {
                    var inner_members: std.ArrayList(Instances.ResolvedMember) = .empty;
                    defer inner_members.deinit(allocator);
                    try Instances.canonicalMembers(allocator, &solved, inner, env, &inner_members);
                    for (inner_members.items) |member| {
                        for (types.captureSpan(member.captures)) |capture| try pending.append(allocator, .{ .ty = capture.ty, .env = member.captures_env });
                    }
                },
                .link, .unbound, .primitive, .erased, .zst, .hole, .mono, .image => {},
            }
        } else false;
        if (contains_itself) census.self_containing_sets += 1;
    }

    if (classes) |out| {
        var class_ids: std.AutoHashMapUnmanaged(Ref, u32) = .empty;
        defer class_ids.deinit(allocator);
        var walked: std.AutoHashMapUnmanaged(Ref, void) = .empty;
        defer walked.deinit(allocator);
        var stack: std.ArrayList(Ref) = .empty;
        defer stack.deinit(allocator);
        var children: std.ArrayList(Ref) = .empty;
        defer children.deinit(allocator);
        for (0..env_count) |env_index| {
            const table_env: Instances.Env = @fromBackingInt(@as(u32, @intCast(env_index)));
            for ([_][]const SolvedType.TypeVarId{ solved.fn_tys.items, solved.local_tys.items }) |table| {
                for (table) |table_ty| {
                    try stack.append(allocator, .{ .ty = table_ty, .env = table_env });
                    while (stack.pop()) |next| {
                        const root = Instances.resolve(&solved, next);
                        const env = root.env;
                        children.clearRetainingCapacity();
                        switch (types.get(root.ty)) {
                            .lambda_set => |set_members| {
                                const entry = try class_ids.getOrPut(allocator, root);
                                if (entry.found_existing) {
                                    try out.append(allocator, entry.value_ptr.*);
                                    continue;
                                }
                                entry.value_ptr.* = @intCast(class_ids.count() - 1);
                                try out.append(allocator, entry.value_ptr.*);
                                try Instances.canonicalMembers(allocator, &solved, set_members, env, &members);
                                try out.append(allocator, @intCast(members.items.len));
                                for (members.items) |member| {
                                    try out.append(allocator, @backingInt(member.symbol));
                                    for (types.captureSpan(member.captures)) |capture| try children.append(allocator, .{ .ty = capture.ty, .env = member.captures_env });
                                }
                            },
                            .record => |fields| {
                                if ((try walked.getOrPut(allocator, root)).found_existing) continue;
                                for (types.fieldSpan(fields)) |field| try children.append(allocator, .{ .ty = field.ty, .env = env });
                            },
                            .tuple => |items| {
                                if ((try walked.getOrPut(allocator, root)).found_existing) continue;
                                for (types.span(items)) |item| try children.append(allocator, .{ .ty = item, .env = env });
                            },
                            .tag_union => |tags| {
                                if ((try walked.getOrPut(allocator, root)).found_existing) continue;
                                for (types.tagSpan(tags)) |tag| {
                                    for (types.span(tag.payloads)) |payload| try children.append(allocator, .{ .ty = payload, .env = env });
                                }
                            },
                            .list, .box => |elem| {
                                if ((try walked.getOrPut(allocator, root)).found_existing) continue;
                                try children.append(allocator, .{ .ty = elem, .env = env });
                            },
                            .named => |named| {
                                if ((try walked.getOrPut(allocator, root)).found_existing) continue;
                                for (types.span(named.args)) |arg| try children.append(allocator, .{ .ty = arg, .env = env });
                                if (named.backing.get()) |backing| try children.append(allocator, .{ .ty = backing.ty, .env = env });
                            },
                            .func => |func| {
                                if ((try walked.getOrPut(allocator, root)).found_existing) continue;
                                for (types.span(func.args)) |arg| try children.append(allocator, .{ .ty = arg, .env = env });
                                try children.append(allocator, .{ .ty = func.callable, .env = env });
                                try children.append(allocator, .{ .ty = func.ret, .env = env });
                            },
                            .link, .unbound, .primitive, .erased, .zst, .hole, .mono, .image => {},
                        }
                        var index = children.items.len;
                        while (index > 0) {
                            index -= 1;
                            try stack.append(allocator, children.items[index]);
                        }
                    }
                }
            }
        }
    }
    return census;
}

/// The LIR counters that show how a user iterator chain was represented.
const UserIterLirCounters = struct {
    box_box_count: usize,
    erased_call_count: usize,
    packed_erased_fn_count: usize,
    switch_count: usize,
    direct_call_count: usize,
};

fn userIterLirCounters(lowered: *const lir.CheckedPipeline.LoweredProgram) TestError!UserIterLirCounters {
    const allocator = std.testing.allocator;
    return .{
        .box_box_count = try reachableProcShapeFieldTotal(allocator, lowered, "box_box_count"),
        .erased_call_count = try reachableProcShapeFieldTotal(allocator, lowered, "erased_call_count"),
        .packed_erased_fn_count = try reachableProcShapeFieldTotal(allocator, lowered, "packed_erased_fn_count"),
        .switch_count = try reachableProcShapeFieldTotal(allocator, lowered, "switch_count"),
        .direct_call_count = try reachableProcShapeFieldTotal(allocator, lowered, "direct_call_count"),
    };
}

/// Lower `source` at `inline_mode`, run it, and require its one `dbg` event
/// to be `expected_dbg`.
fn lowerAndRunUserIter(source: []const u8, inline_mode: lir.CheckedPipeline.InlineMode, expected_dbg: []const u8) TestError!UserIterLirCounters {
    const allocator = std.testing.allocator;
    var optimized = try lowerModuleWithOptions(allocator, source, inline_mode, .{ .tag_reachability = true });
    defer optimized.deinit(allocator);

    var run = try runLoweredWithHostEvents(allocator, &optimized.lowered);
    defer run.deinit(allocator);
    try std.testing.expectEqual(eval.RuntimeHostEnv.Termination.returned, run.termination);
    try std.testing.expectEqual(@as(usize, 1), run.events.len);
    switch (run.events[0]) {
        .dbg => |msg| try std.testing.expectEqualStrings(expected_dbg, msg),
        .expect_failed, .crashed, .effect => return error.TestUnexpectedResult,
    }
    return try userIterLirCounters(&optimized.lowered);
}

/// What one user-iterator program is expected to solve and lower to at one
/// inline mode.
const UserIterExpectation = struct {
    multi_member_sets: usize,
    max_members: usize,
    self_containing_sets: usize,
    box_box_count: usize,
    erased_call_count: usize = 0,
    packed_erased_fn_count: usize = 0,
};

/// Measure `source` at `inline_mode`, run it (its one `dbg` event must be
/// `expected_dbg`), and compare with `expected`. A mismatch prints what was
/// observed and returns false, so one test reports every mode it measures.
fn userIterMatches(
    name: []const u8,
    source: []const u8,
    inline_mode: lir.CheckedPipeline.InlineMode,
    expected_dbg: []const u8,
    expected: UserIterExpectation,
) TestError!bool {
    const census = try lambdaSolvedSetCensus(source, inline_mode);
    const counters = try lowerAndRunUserIter(source, inline_mode, expected_dbg);
    const observed: UserIterExpectation = .{
        .multi_member_sets = census.multi_member_sets,
        .max_members = census.max_members,
        .self_containing_sets = census.self_containing_sets,
        .box_box_count = counters.box_box_count,
        .erased_call_count = counters.erased_call_count,
        .packed_erased_fn_count = counters.packed_erased_fn_count,
    };
    if (std.meta.eql(observed, expected)) return true;
    std.debug.print("user iter {s} [{s}]: observed {any}\n", .{ name, @tagName(inline_mode), observed });
    return false;
}

/// The expectations of one program at both inline modes.
const UserIterCase = struct {
    name: []const u8,
    source: []const u8,
    dbg: []const u8,
    none: UserIterExpectation,
    wrappers: UserIterExpectation,
};

fn expectUserIterCases(cases: []const UserIterCase) TestError!void {
    var all_match = true;
    for (cases) |case| {
        all_match = (try userIterMatches(case.name, case.source, .none, case.dbg, case.none)) and all_match;
        all_match = (try userIterMatches(case.name, case.source, .wrappers, case.dbg, case.wrappers)) and all_match;
    }
    if (!all_match) return error.TestUnexpectedResult;
}

/// The lowering a chain reaches once every lambda set is specialized per
/// chain: no set holds two members, none contains itself, and nothing is
/// boxed or erased.
const user_iter_fused: UserIterExpectation = .{
    .multi_member_sets = 0,
    .max_members = 1,
    .self_containing_sets = 0,
    .box_box_count = 0,
};

const user_iter_chain_main =
    \\main : I64
    \\main = {
    \\    offset = 10.I64
    \\    add_offset = |x| x + offset
    \\    total = MyIter.from_list([1.I64, 2, 3, 4]).map(add_offset).keep_if(|x| x > 12).fold(0, |acc, x| acc + x)
    \\    dbg total
    \\    total
    \\}
;

// (a) A `map(f).keep_if(g)` chain over a list, consumed at once, fuses at
// both modes. At `.wrappers` the chain's step closures become callable
// workers, and each worker's `rest` inlines the adapter that builds the
// worker's source, so the rest is the worker again and no set holds both.
test "MyIter lambda sets: map keep_if chain consumed at once" {
    try expectUserIterCases(&.{
        .{
            .name = "next-based",
            .source = my_iter_with_next ++ user_iter_chain_main,
            .dbg = "27",
            .none = user_iter_fused,
            .wrappers = user_iter_fused,
        },
        .{
            .name = "direct",
            .source = my_iter_direct ++ user_iter_chain_main,
            .dbg = "27",
            .none = user_iter_fused,
            .wrappers = user_iter_fused,
        },
    });
}

const user_iter_two_sites_main =
    \\main : I64
    \\main = {
    \\    offset = 10.I64
    \\    add_offset = |x| x + offset
    \\    scale = 3.I64
    \\    times_scale = |x| x * scale
    \\    first = MyIter.from_list([1.I64, 2, 3]).map(add_offset).fold(0, |acc, x| acc + x)
    \\    second = MyIter.from_list([4.I64, 5]).map(times_scale).fold(0, |acc, x| acc + x)
    \\    total = first + second
    \\    dbg total
    \\    total
    \\}
;

// (b) One adapter used at two call sites with different closures. Its
// target is `user_iter_fused` for every case at both modes: neither site's
// closure set holds the other site's closure. At `.none` the one `map`
// function serves both sites, so its transform's lambda set is
// `{add_offset, times_scale}`.
test "MyIter lambda sets: one adapter at two call sites" {
    try expectUserIterCases(&.{
        .{
            .name = "next-based",
            .source = my_iter_with_next ++ user_iter_two_sites_main,
            .dbg = "63",
            .none = user_iter_fused,
            .wrappers = user_iter_fused,
        },
        .{
            .name = "direct",
            .source = my_iter_direct ++ user_iter_two_sites_main,
            .dbg = "63",
            .none = user_iter_fused,
            .wrappers = user_iter_fused,
        },
    });
}

const user_iter_callback_main =
    \\apply : MyIter(I64), (MyIter(I64) -> MyIter(I64)) -> MyIter(I64)
    \\apply = |iterator, adapt| adapt(iterator)
    \\
    \\main : I64
    \\main = {
    \\    offset = 10.I64
    \\    add_offset = |x| x + offset
    \\    total = apply(MyIter.from_list([1.I64, 2, 3]), |inner| inner.map(add_offset)).fold(0, |acc, x| acc + x)
    \\    dbg total
    \\    total
    \\}
;

// (c) A callback typed `MyIter(I64) -> MyIter(I64)` that maps its argument.
// The callback's argument and result are two occurrences of one Monotype in
// one function type, typed at independent roots, so the result's step set is
// not the argument's: nothing contains itself and nothing is boxed, and it
// fuses at both modes.
test "MyIter lambda sets: callback from iterator to iterator" {
    try expectUserIterCases(&.{
        .{
            .name = "next-based",
            .source = my_iter_with_next ++ user_iter_callback_main,
            .dbg = "36",
            .none = user_iter_fused,
            .wrappers = user_iter_fused,
        },
        .{
            .name = "direct",
            .source = my_iter_direct ++ user_iter_callback_main,
            .dbg = "36",
            .none = user_iter_fused,
            .wrappers = user_iter_fused,
        },
    });
}

// Two chains held in the fields of one record, each consumed by its own
// code. The fields are two occurrences of one Monotype in one record type,
// and nothing relates their values, so their step sets stay apart: neither
// holds the other chain's step closure, and it fuses at both modes.
test "MyIter lambda sets: two chains in one record" {
    try expectUserIterCases(&.{.{
        .name = "record fields",
        .source = my_iter_direct ++
            \\main : I64
            \\main = {
            \\    offset = 10.I64
            \\    add_offset = |x| x + offset
            \\    pair = { a: MyIter.from_list([1.I64, 2]).map(add_offset), b: MyIter.from_list([3.I64, 4]).keep_if(|x| x > 3) }
            \\    var $sum = pair.a.fold(0, |acc, x| acc + x)
            \\    var $rest = pair.b
            \\    while Bool.True {
            \\        match ($rest.step)() {
            \\            Done => break
            \\            Skip({ rest }) => {
            \\                $rest = rest
            \\            }
            \\            One({ item, rest }) => {
            \\                $sum = $sum + item
            \\                $rest = rest
            \\            }
            \\        }
            \\    }
            \\    total = $sum
            \\    dbg total
            \\    total
            \\}
        ,
        .dbg = "27",
        .none = user_iter_fused,
        .wrappers = user_iter_fused,
    }});
}

// Solving is order-independent: visiting each binding group's bodies in the
// opposite order solves and specializes every program above to the same
// lambda-set classes as the pipeline's order. Generalization needs only that
// callee groups finish first.
test "MyIter lambda sets: body order does not change the solved classes" {
    const allocator = std.testing.allocator;
    const sources = [_][]const u8{
        my_iter_with_next ++ user_iter_chain_main,
        my_iter_direct ++ user_iter_chain_main,
        my_iter_with_next ++ user_iter_two_sites_main,
        my_iter_direct ++ user_iter_two_sites_main,
        my_iter_with_next ++ user_iter_callback_main,
        my_iter_direct ++ user_iter_callback_main,
    };
    for (sources) |source| {
        inline for (.{ lir.CheckedPipeline.InlineMode.none, lir.CheckedPipeline.InlineMode.wrappers }) |mode| {
            var by_groups: std.ArrayList(u32) = .empty;
            defer by_groups.deinit(allocator);
            var by_reversed: std.ArrayList(u32) = .empty;
            defer by_reversed.deinit(allocator);
            _ = try lambdaSolvedSetCensusInOrder(source, mode, .binding_groups, &by_groups, null);
            _ = try lambdaSolvedSetCensusInOrder(source, mode, .binding_groups_reversed, &by_reversed, null);
            try std.testing.expectEqualSlices(u32, by_groups.items, by_reversed.items);
        }
    }
}

// (d) A chain that grows by one `map` per loop iteration has no bound on its
// depth, so its step set genuinely contains itself and is boxed; it must
// compile and compute the right total. At `.wrappers` the set holds the
// `map` step and its callable worker, whose rest is the worker again.
test "MyIter lambda sets: chain grown in a loop" {
    try expectUserIterCases(&.{.{
        .name = "growing",
        .source = my_iter_with_next ++
            \\main : I64
            \\main = {
            \\    offset = 1.I64
            \\    add_offset = |x| x + offset
            \\    var $chain = MyIter.from_list([1.I64, 2, 3])
            \\    var $round = 0.I64
            \\    while $round < 3 {
            \\        $chain = $chain.map(add_offset)
            \\        $round = $round + 1
            \\    }
            \\    total = $chain.fold(0, |acc, x| acc + x)
            \\    dbg total
            \\    total
            \\}
        ,
        .dbg = "15",
        .none = .{ .multi_member_sets = 1, .max_members = 2, .self_containing_sets = 1, .box_box_count = 3 },
        .wrappers = .{ .multi_member_sets = 1, .max_members = 2, .self_containing_sets = 1, .box_box_count = 8 },
    }});
}

// The opaque form of the next-based chain. An opaque record is laid out as
// its backing, like a nominal one, so it fuses exactly as the nominal form
// does.
test "MyIter lambda sets: opaque chain" {
    try expectUserIterCases(&.{.{
        .name = "opaque next-based",
        .source = my_iter_opaque_with_next ++ user_iter_chain_main,
        .dbg = "27",
        .none = user_iter_fused,
        .wrappers = user_iter_fused,
    }});
}

// A callable worker's `rest` inlines only a call whose callee builds the
// worker's own source. Here `alt_a`'s step builds its rest with `alt_b` and
// `alt_b`'s with `alt_a`, so the loop's set genuinely holds both steps. No
// worker's rest call builds its source, so at `.wrappers` those calls stay
// calls and the alternating steps' workers share sets with the original
// steps (two sets, the larger with three members). The `from_list_at`
// worker's rest still closes.
test "MyIter lambda sets: a worker's rest built by another adapter stays a call" {
    try expectUserIterCases(&.{.{
        .name = "alternating adapters",
        .source = my_iter_direct ++
            \\alt_a : MyIter(a) -> MyIter(a)
            \\alt_a = |iterator| MyIter.{ step: || match (iterator.step)() {
            \\    Done => Done
            \\    Skip({ rest }) => Skip({ rest: alt_b(rest) })
            \\    One({ item, rest }) => One({ item, rest: alt_b(rest) })
            \\} }
            \\
            \\alt_b : MyIter(a) -> MyIter(a)
            \\alt_b = |iterator| MyIter.{ step: || match (iterator.step)() {
            \\    Done => Done
            \\    Skip({ rest }) => Skip({ rest: alt_a(rest) })
            \\    One({ item, rest }) => One({ item, rest: alt_a(rest) })
            \\} }
            \\
            \\main : I64
            \\main = {
            \\    total = alt_a(MyIter.from_list([1.I64, 2, 3])).fold(0, |acc, x| acc + x)
            \\    dbg total
            \\    total
            \\}
        ,
        .dbg = "6",
        .none = .{ .multi_member_sets = 1, .max_members = 2, .self_containing_sets = 0, .box_box_count = 0 },
        .wrappers = .{ .multi_member_sets = 2, .max_members = 3, .self_containing_sets = 0, .box_box_count = 0 },
    }});
}

// The inline limits still bound a worker's `rest`. `held_keep_if` puts its
// iterator in a list, so the step closure becomes a callable worker inside
// the inlined `held_keep_if`. The worker's rest call to `held_keep_if` would
// re-enter that active inline with no smaller known argument, so the
// recursion rule keeps it a call, and the step's set holds the step and its
// worker.
test "MyIter lambda sets: a worker's rest call refused by the recursion rule stays a call" {
    try expectUserIterCases(&.{.{
        .name = "held adapter",
        .source = my_iter_direct ++
            \\held_keep_if : MyIter(a), (a -> Bool) -> MyIter(a)
            \\held_keep_if = |iterator, predicate| {
            \\    it = MyIter.{ step: || match (iterator.step)() {
            \\        Done => Done
            \\        Skip({ rest }) => Skip({ rest: held_keep_if(rest, predicate) })
            \\        One({ item, rest }) => if predicate(item) { One({ item, rest: held_keep_if(rest, predicate) }) } else { Skip({ rest: held_keep_if(rest, predicate) }) }
            \\    } }
            \\    held = [it]
            \\    match List.first(held) {
            \\        Ok(x) => x
            \\        Err(_) => it
            \\    }
            \\}
            \\
            \\main : I64
            \\main = {
            \\    total = held_keep_if(MyIter.from_list([1.I64, 2, 3]), |x| x > 1).fold(0, |acc, x| acc + x)
            \\    dbg total
            \\    total
            \\}
        ,
        .dbg = "5",
        .none = user_iter_fused,
        .wrappers = .{ .multi_member_sets = 1, .max_members = 2, .self_containing_sets = 0, .box_box_count = 0 },
    }});
}

// Lambda-set generalization (design.md "Lambda Set Generalization" and
// "Lambda Set Instances"). Each program is solved at inline mode `.none`, its
// census under every instance is compared, and it is run.

const PolymorphismExpectation = struct {
    multi_member_sets: usize,
    /// Functions lowered at a further instance of their group.
    instance_fns: usize,
    /// Distinct instances summed over every generalized group, the
    /// program's lambdas and helpers included.
    instances: usize,
};

fn expectPolymorphism(source: []const u8, expected_dbg: []const u8, expected: PolymorphismExpectation) TestError!void {
    var specialized: postcheck.LambdaSolved.Instances.Census = .{};
    const census = try lambdaSolvedSetCensusInOrder(source, .none, .binding_groups, null, &specialized);
    _ = try lowerAndRunUserIter(source, .none, expected_dbg);
    const observed: PolymorphismExpectation = .{
        .multi_member_sets = census.multi_member_sets,
        .instance_fns = specialized.instance_fns,
        .instances = specialized.instances,
    };
    if (std.meta.eql(observed, expected)) return;
    std.debug.print("polymorphism: observed {any}\n", .{observed});
    return error.TestUnexpectedResult;
}

const poly_functions =
    \\inc : I64 -> I64
    \\inc = |x| x + 1
    \\
    \\double : I64 -> I64
    \\double = |x| x * 2
    \\
    \\apply : (I64 -> I64), I64 -> I64
    \\apply = |f, v| f(v)
    \\
    \\
;

// A closure's capture slots are locals of its own, supplied by the reference
// that names it, so a local helper that captures a local of its enclosing
// function is generalized like any other function: each call site
// instantiates it with its own callback, and no set merges the two.
test "lambda set generalization: a capturing local helper applied to two closures" {
    try expectPolymorphism(
        \\main : I64
        \\main = {
        \\    k = 3.I64
        \\    helper = |g| g(k)
        \\    total = helper(|v| v + 1) + helper(|v| v * 2)
        \\    dbg total
        \\    total
        \\}
    , "10", .{ .multi_member_sets = 0, .instance_fns = 1, .instances = 4 });
}

// A capturing closure inside a capturing closure: each level is its own
// group, and each instance of the outer helper instantiates the inner one
// at the outer instance's callback.
test "lambda set generalization: a capturing closure nested two levels deep" {
    try expectPolymorphism(nested_capturing_closures, "50", .{ .multi_member_sets = 0, .instance_fns = 4, .instances = 10 });
}

const nested_capturing_closures =
    \\main : I64
    \\main = {
    \\    k = 3.I64
    \\    outer = |g| {
    \\        inner = |h| h(k) + g(k)
    \\        inner(|v| v + 1) + inner(|v| v * 2)
    \\    }
    \\    total = outer(|v| v - 1) + outer(|v| v + 10)
    \\    dbg total
    \\    total
    \\}
;

/// Solve `source` at inline mode `.none` and give the solved program to
/// `inspect`.
fn inspectSolved(
    source: []const u8,
    comptime Result: type,
    comptime inspect: fn (*const postcheck.LambdaSolved.Ast.Program) TestError!Result,
    inline_mode: lir.CheckedPipeline.InlineMode,
) TestError!Result {
    const allocator = std.testing.allocator;
    var resources = try helpers.parseProgram(allocator, .module, source, &.{}, .{ .io = std.testing.io, .pre_published_builtin = try sharedPrePublishedBuiltin() });
    defer helpers.cleanupParseAndCanonical(allocator, resources);
    var solved = try solveParsed(&resources, inline_mode, .binding_groups);
    defer solved.deinit();
    return try inspect(&solved);
}

/// How much one solve of a program made.
const SolvedSize = struct {
    types: usize,
    scheme_nodes: usize,
    instantiations: usize,
};

fn solvedSize(solved: *const postcheck.LambdaSolved.Ast.Program) TestError!SolvedSize {
    return .{
        .types = solved.types.varCount(),
        .scheme_nodes = solved.poly.scheme_nodes.items.len,
        .instantiations = solved.poly.instantiations.items.len,
    };
}

/// A function nested `depth` lambdas deep, applied to `depth` arguments
/// `uses` times.
fn curriedLambdasSource(allocator: std.mem.Allocator, depth: usize, uses: usize) std.mem.Allocator.Error![]u8 {
    var source: std.ArrayList(u8) = .empty;
    errdefer source.deinit(allocator);
    try source.appendSlice(allocator, "f = ");
    for (0..depth) |_| try source.appendSlice(allocator, "|_| ");
    try source.appendSlice(allocator, "1.U64\nmain : U64\nmain = ");
    for (0..uses) |use| {
        if (use != 0) try source.appendSlice(allocator, " + ");
        try source.appendSlice(allocator, "f");
        for (0..depth) |_| try source.appendSlice(allocator, "(0)");
    }
    try source.appendSlice(allocator, "\n");
    return try source.toOwnedSlice(allocator);
}

// Each lambda of a curried function is its own generalized group, whose
// function type returns the next lambda's. Instantiating a group copies
// nothing: a lambda's scheme holds one delayed image of the next lambda's
// type, and a reference reads the whole nest through one chain, so the
// types, scheme nodes and instantiations a solve makes all grow linearly
// with the nesting depth, whether the function is used once or twice.
test "issue 13560: curried lambdas solve in linear work" {
    const allocator = std.testing.allocator;
    for ([_]usize{ 1, 2 }) |uses| {
        var sizes: [3]SolvedSize = undefined;
        for ([_]usize{ 16, 32, 64 }, &sizes) |depth, *out| {
            const source = try curriedLambdasSource(allocator, depth, uses);
            defer allocator.free(source);
            out.* = try inspectSolved(source, SolvedSize, solvedSize, .none);
        }
        // Compare deltas to remove fixed module work. A linear delta
        // doubles; quadratic work approaches four times the preceding delta.
        inline for (@typeInfo(SolvedSize).@"struct".field_names) |field_name| {
            const small = @field(sizes[0], field_name);
            const medium = @field(sizes[1], field_name);
            const large = @field(sizes[2], field_name);
            const linear = small <= medium and medium <= large and
                large - medium <= ((medium - small) *| 5) / 2;
            if (!linear) std.debug.print("issue 13560 {s} grew nonlinearly at {d} uses: {d}->{d}->{d}\n", .{ field_name, uses, small, medium, large });
            try std.testing.expect(linear);
        }
    }
}

/// A chain of `count` first-order `I64 -> I64` functions, each calling the
/// one before it once and the first one `calls` more times, with `main`
/// calling the last one twice. `main` is evaluated at compile time, so every
/// function makes a constant number of calls that reach the chain.
fn firstOrderChainSource(allocator: std.mem.Allocator, count: usize, calls: usize) std.mem.Allocator.Error![]u8 {
    var source: std.ArrayList(u8) = .empty;
    errdefer source.deinit(allocator);
    for (0..count) |index| {
        const head = try std.fmt.allocPrint(allocator, "f{d} : I64 -> I64\nf{d} = |x| ", .{ index, index });
        defer allocator.free(head);
        try source.appendSlice(allocator, head);
        if (index == 0) {
            try source.appendSlice(allocator, "x + 1");
        } else {
            const previous = try std.fmt.allocPrint(allocator, "f{d}(x) * 2", .{index - 1});
            defer allocator.free(previous);
            try source.appendSlice(allocator, previous);
            for (0..calls) |call| {
                const term = try std.fmt.allocPrint(allocator, " + f0(x + {d})", .{call});
                defer allocator.free(term);
                try source.appendSlice(allocator, term);
            }
        }
        try source.appendSlice(allocator, "\n\n");
    }
    const main = try std.fmt.allocPrint(allocator, "main : I64\nmain = f{d}(3) + f{d}(4)\n", .{ count - 1, count - 1 });
    defer allocator.free(main);
    try source.appendSlice(allocator, main);
    return try source.toOwnedSlice(allocator);
}

/// What solving a first-order program made: its types, its scheme nodes,
/// and the instantiations references made beyond each binding group's own
/// identity row.
const FirstOrderSolve = struct {
    types: usize,
    scheme_nodes: usize,
    reference_instantiations: usize,
};

fn firstOrderSolve(solved: *const postcheck.LambdaSolved.Ast.Program) TestError!FirstOrderSolve {
    return .{
        .types = solved.types.varCount(),
        .scheme_nodes = solved.poly.scheme_nodes.items.len,
        .reference_instantiations = solved.poly.instantiations.items.len - solved.binding_groups.count(),
    };
}

// repro for https://github.com/roc-lang/roc/issues/13498
// A function with no function type in its signature or anywhere in its body,
// that no function value names, needs no lambda-set solving (design.md
// "First-Order Functions"): Lambda Solved leaves its body unsolved, gives it
// no scheme, and instantiates nothing where it is called. Solving such a
// program then makes no scheme nodes and no instantiations however many calls
// it has, and the same number of solved types however much body each
// function has.
test "issue 13498: pure first-order functions bypass lambda-set solving" {
    for ([_]usize{ 4, 16 }) |count| {
        var sizes: [2]FirstOrderSolve = undefined;
        for ([_]usize{ 2, 8 }, &sizes) |calls, *out| {
            const source = try firstOrderChainSource(std.testing.allocator, count, calls);
            defer std.testing.allocator.free(source);
            out.* = try inspectSolved(source, FirstOrderSolve, firstOrderSolve, .none);
            try std.testing.expectEqual(@as(usize, 0), out.scheme_nodes);
            try std.testing.expectEqual(@as(usize, 0), out.reference_instantiations);
        }
        try std.testing.expectEqual(sizes[0].types, sizes[1].types);
    }
}

// design.md "First-Order Functions": a function whose signature holds no
// function type still has its body solved when that body builds a closure or
// calls a higher-order function, when a function value names it, or when one
// of its tag rows is joined into a wider row. Every other first-order
// function, tag unions included, is left unsolved, and the program computes
// the same values either way.
test "issue 13498: first-order bypass keeps closures, function values and row joins" {
    try expectOptimizedDbgEvents(
        \\double : I64 -> I64
        \\double = |x| x * 2
        \\
        \\with_closure : I64 -> I64
        \\with_closure = |n| List.fold(List.map([n, n + 1], |v| v + n), 0, |acc, v| acc + v)
        \\
        \\apply : (I64 -> I64), I64 -> I64
        \\apply = |f, x| f(x)
        \\
        \\Size : [Small, Big(I64)]
        \\
        \\classify : I64 -> Size
        \\classify = |n| if n > 10 { Big(n) } else { Small }
        \\
        \\size_value : Size -> I64
        \\size_value = |size|
        \\    match size {
        \\        Small => 0
        \\        Big(n) => n
        \\    }
        \\
        \\widen : I64 -> [Huge, Small, Big(I64)]
        \\widen = |n| if n > 100 { Huge } else { classify(n) }
        \\
        \\widened_value : I64 -> I64
        \\widened_value = |n|
        \\    match widen(n) {
        \\        Huge => 1000
        \\        Small => 0
        \\        Big(k) => k
        \\    }
        \\
        \\main : I64
        \\main = {
        \\    dbg double(3)
        \\    dbg with_closure(2)
        \\    dbg apply(double, 5)
        \\    dbg size_value(classify(20))
        \\    dbg size_value(classify(1))
        \\    dbg widened_value(500)
        \\    dbg widened_value(50)
        \\    0
        \\}
    , &.{ "6", "9", "10", "20", "0", "1000", "50" });
}

/// How the instances of a definer group classify the references its bodies
/// make to one callee group (`Instances.referenceEnv`).
const NamedInstances = struct {
    /// References from the definer's bodies to the callee.
    references: usize = 0,
    /// The definer's instances, its first included.
    definer_instances: usize = 0,
    /// Distinct callee instances those references name, read under every
    /// instance of the definer.
    named: usize = 0,
    /// Of those, the ones named under the definer's further instances.
    named_under_further: usize = 0,
    /// Of those, the ones that are the callee's first instance.
    named_under_further_global: usize = 0,
    /// The callee's instances, its first included.
    callee_instances: usize = 0,
};

/// `NamedInstances` for the definer and callee group pair whose references
/// name the most distinct callee instances.
fn widestNamedInstances(solved: *const postcheck.LambdaSolved.Ast.Program) TestError!NamedInstances {
    const allocator = std.testing.allocator;
    const Instances = postcheck.LambdaSolved.Instances;
    const table = &solved.instances;
    const poly = &solved.poly;
    var widest: NamedInstances = .{};
    var named: std.AutoHashMapUnmanaged(Instances.Env, void) = .empty;
    defer named.deinit(allocator);
    var named_under_further: std.AutoHashMapUnmanaged(Instances.Env, void) = .empty;
    defer named_under_further.deinit(allocator);
    for (0..poly.schemes.items.len) |definer| {
        if (table.group_classes[definer] < 2) continue;
        for (0..poly.schemes.items.len) |callee| {
            named.clearRetainingCapacity();
            named_under_further.clearRetainingCapacity();
            var pair: NamedInstances = .{
                .definer_instances = table.group_classes[definer],
                .callee_instances = table.group_classes[callee],
            };
            const callee_fn = solved.binding_groups.group(callee)[0];
            for (0..solved.lifted.exprCount()) |expr_index| {
                const expr: postcheck.MonotypeLifted.Ast.ExprId = @fromBackingInt(@as(u32, @intCast(expr_index)));
                const inst = poly.expr_insts.get(expr) orelse continue;
                const row = poly.instantiations.items[@backingInt(inst)];
                if (row.group != callee or poly.fn_groups.items[@backingInt(row.context.?)] != definer) continue;
                pair.references += 1;
                try named.put(allocator, Instances.referenceEnv(solved, expr, callee_fn, .global), {});
                for (1..table.instances.items.len) |env_index| {
                    const env: Instances.Env = @fromBackingInt(@as(u32, @intCast(env_index)));
                    if (table.envGroup(env) != definer) continue;
                    const callee_env = Instances.referenceEnv(solved, expr, callee_fn, env);
                    try named.put(allocator, callee_env, {});
                    try named_under_further.put(allocator, callee_env, {});
                }
            }
            pair.named = named.count();
            pair.named_under_further = named_under_further.count();
            pair.named_under_further_global = @intFromBool(named_under_further.contains(.global));
            if (pair.named > widest.named) widest = pair;
        }
    }
    return widest;
}

// Each instance of a definer reads the instantiations its body makes under
// its own environment, so the occurrences a further instance adds to a
// callee group are classified apart from the first instance's: the outer
// helper's two instances name four distinct instances of the inner one.
test "lambda set instances: a further instance names the callee instances its own occurrences were assigned" {
    const observed = try inspectSolved(nested_capturing_closures, NamedInstances, widestNamedInstances, .none);
    try std.testing.expectEqual(NamedInstances{
        .references = 2,
        .definer_instances = 2,
        .named = 4,
        .named_under_further = 2,
        .named_under_further_global = 0,
        .callee_instances = 4,
    }, observed);
}

/// What members naming a generalized group's identity instantiation read as
/// (`Instances.memberEnv`), over every generalized group.
const IdentityReadings = struct {
    generalized_groups: usize = 0,
    /// Generalized groups nothing instantiated.
    uninstantiated_groups: usize = 0,
    /// Readings under a further instance of the member's own group.
    own_further_readings: usize = 0,
    /// Readings under a further instance of another group.
    other_further_readings: usize = 0,
};

/// Reads a member naming each generalized group's identity instantiation
/// under every environment, and checks each reading: under the global
/// environment and under another group's further instance it names the
/// group's first instance, which for a group nothing instantiated is its
/// own types; under a further instance of its own group it names that
/// instance.
fn identityReadings(solved: *const postcheck.LambdaSolved.Ast.Program) TestError!IdentityReadings {
    const Instances = postcheck.LambdaSolved.Instances;
    const table = &solved.instances;
    var readings: IdentityReadings = .{};
    for (solved.poly.schemes.items, 0..) |scheme, group_index| {
        if (!scheme.isGeneric()) continue;
        const group: u32 = @intCast(group_index);
        readings.generalized_groups += 1;
        if (table.group_classes[group_index] == 0) readings.uninstantiated_groups += 1;
        const member: postcheck.LambdaSolved.Type.FnMember = .{
            .lambda = solved.lifted.getFn(solved.binding_groups.group(group_index)[0]).symbol,
            .captures = .empty(),
            .inst = postcheck.LambdaSolved.Ast.Polymorphism.identity(group),
        };
        try std.testing.expectEqual(Instances.Env.global, Instances.memberEnv(solved, member, .global));
        for (1..table.instances.items.len) |env_index| {
            const env: Instances.Env = @fromBackingInt(@as(u32, @intCast(env_index)));
            if (table.envGroup(env) == group) {
                readings.own_further_readings += 1;
                try std.testing.expectEqual(env, Instances.memberEnv(solved, member, env));
            } else {
                readings.other_further_readings += 1;
                try std.testing.expectEqual(Instances.Env.global, Instances.memberEnv(solved, member, env));
            }
        }
    }
    return readings;
}

// A member naming a group's identity instantiation is one of the group's own
// lambdas in its own types: it names the instance those types are read under.
test "lambda set instances: identity members read the instance of their own group" {
    const observed = try inspectSolved(nested_capturing_closures, IdentityReadings, identityReadings, .none);
    try std.testing.expectEqual(IdentityReadings{
        .generalized_groups = 6,
        .uninstantiated_groups = 0,
        .own_further_readings = 4,
        .other_further_readings = 20,
    }, observed);
}

// Call-pattern cloning leaves every original function unreferenced: each
// generalized group is instantiated nowhere, its identity row is its only
// instance, and its members read its own types in the global environment.
// The first-order `inc` and `double` are left unsolved and have no scheme
// (design.md "First-Order Functions"), so `apply` is the generalized group.
test "lambda set instances: a generalized group nothing instantiated reads its own types" {
    const observed = try inspectSolved(poly_functions ++
        \\main : I64
        \\main = {
        \\    total = apply(inc, 3) + apply(double, 4)
        \\    dbg total
        \\    total
        \\}
    , IdentityReadings, identityReadings, .wrappers);
    try std.testing.expectEqual(IdentityReadings{
        .generalized_groups = 1,
        .uninstantiated_groups = 1,
        .own_further_readings = 0,
        .other_further_readings = 0,
    }, observed);
}

// A recursive capturing closure and a capturing closure inside it that calls
// it back reference each other, so they are one binding group with one
// scheme: each call site's instance copies both.
test "lambda set generalization: mutually recursive capturing closures" {
    try expectPolymorphism(
        \\main : I64
        \\main = {
        \\    k = 2.I64
        \\    walk = |f, n|
        \\        if n == 0 {
        \\            f(k)
        \\        } else {
        \\            step = |m| walk(f, m)
        \\            step(n - 1)
        \\        }
        \\    total = walk(|v| v * 10, 3) + walk(|v| v + 100, 2)
        \\    dbg total
        \\    total
        \\}
    , "122", .{ .multi_member_sets = 0, .instance_fns = 2, .instances = 4 });
}

// The definer joins the captured local's set with another closure after the
// capturing closure is built. The closure's capture slot is instantiated at
// its reference and unified with the captured local there, so the later join
// reaches the closure's capture too: the closure dispatches over the joined
// set.
test "lambda set generalization: a capture stays tied to the local its definer joins later" {
    try expectPolymorphism(
        \\main : I64
        \\main = {
        \\    g = |v| v + 1
        \\    c = |x| g(x) * 10
        \\    h = if c(1) > 5 { g } else { |v| v * 2 }
        \\    total = c(2) + h(3)
        \\    dbg total
        \\    total
        \\}
    , "34", .{ .multi_member_sets = 1, .instance_fns = 0, .instances = 2 });
}

// A closure that captures a callable escapes its definer and is called
// remotely: each call of the definer instantiates the closure with the
// callable it captures there.
test "lambda set generalization: an escaping closure capturing a callable" {
    try expectPolymorphism(
        \\make : (I64 -> I64) -> (I64 -> I64)
        \\make = |f| |x| f(x) + 1
        \\
        \\main : I64
        \\main = {
        \\    a = make(|v| v * 2)
        \\    b = make(|v| v - 3)
        \\    total = a(10) + b(10)
        \\    dbg total
        \\    total
        \\}
    , "29", .{ .multi_member_sets = 0, .instance_fns = 2, .instances = 6 });
}

// A local helper that captures nothing is its own binding group, so each
// call site instantiates it with its own callback.
test "lambda set generalization: a local helper applied at two sites with different closures" {
    try expectPolymorphism(
        \\main : I64
        \\main = {
        \\    helper = |g, v| g(v)
        \\    total = helper(|v| v + 1, 1) + helper(|v| v * 2, 5)
        \\    dbg total
        \\    total
        \\}
    , "12", .{ .multi_member_sets = 0, .instance_fns = 1, .instances = 4 });
}

// A closure returned from a generalized function is instantiated at each
// remote use; two uses at equal instantiations share the function itself.
// The closure is a group of its own, so `make_adder` and the closure each
// count one instance.
test "lambda set generalization: an escaping closure instantiated remotely" {
    try expectPolymorphism(
        \\make_adder : I64 -> (I64 -> I64)
        \\make_adder = |n| |x| x + n
        \\
        \\main : I64
        \\main = {
        \\    a = make_adder(1)
        \\    b = make_adder(2)
        \\    total = a(10) + b(20)
        \\    dbg total
        \\    total
        \\}
    , "33", .{ .multi_member_sets = 0, .instance_fns = 0, .instances = 2 });
}

// Two mutually recursive functions are one binding group with one scheme:
// each instance copies both.
test "lambda set generalization: mutual recursion shares one instantiation" {
    try expectPolymorphism(poly_functions ++
        \\ping : (I64 -> I64), I64 -> I64
        \\ping = |f, n| if n == 0 { f(n) } else { pong(f, n - 1) }
        \\
        \\pong : (I64 -> I64), I64 -> I64
        \\pong = |f, n| if n == 0 { f(n) } else { ping(f, n - 1) }
        \\
        \\main : I64
        \\main = {
        \\    total = ping(inc, 4) + pong(double, 3)
        \\    dbg total
        \\    total
        \\}
    , "1", .{ .multi_member_sets = 0, .instance_fns = 2, .instances = 4 });
}

// A function value inside a `Box` is erased in every instance of a
// generalized function that boxes it.
test "lambda set generalization: a Box boundary inside a generalized function" {
    try expectPolymorphism(poly_functions ++
        \\boxed : (I64 -> I64) -> Box((I64 -> I64))
        \\boxed = |f| Box.box(f)
        \\
        \\main : I64
        \\main = {
        \\    first = Box.unbox(boxed(inc))
        \\    second = Box.unbox(boxed(double))
        \\    total = first(1) + second(2)
        \\    dbg total
        \\    total
        \\}
    , "6", .{ .multi_member_sets = 0, .instance_fns = 3, .instances = 8 });
}

// Instantiations equal as types are one instance: three calls at two
// distinct callbacks make one copy of `apply`.
test "lambda set generalization: equal instantiations share one copy" {
    try expectPolymorphism(poly_functions ++
        \\main : I64
        \\main = {
        \\    total = apply(inc, 1) + apply(double, 2) + apply(double, 3)
        \\    dbg total
        \\    total
        \\}
    , "12", .{ .multi_member_sets = 0, .instance_fns = 1, .instances = 4 });
}

// Each `if` joins the closures `make` returns at two instantiations into one
// set, which holds `make`'s inner lambda twice. The two sets are equal, but
// their instantiations were made in opposite orders, so the members of one
// lambda pair up only as sets, not by position: `apply(a, 10)` and
// `apply(b, 10)` are one instance, and the two sets are one class.
test "lambda set generalization: equal sets holding one lambda at instantiations made in opposite orders" {
    try expectPolymorphism(poly_functions ++
        \\make : (I64 -> I64) -> (I64 -> I64)
        \\make = |f| |x| f(x) + 1
        \\
        \\main : I64
        \\main = {
        \\    n = apply(inc, 0)
        \\    a = if n > 0 { make(inc) } else { make(double) }
        \\    b = if n > 0 { make(double) } else { make(inc) }
        \\    total = apply(a, 10) + apply(b, 10)
        \\    dbg total
        \\    total
        \\}
    , "33", .{ .multi_member_sets = 1, .instance_fns = 3, .instances = 8 });
}

// `e` is `twice`'s inner closure capturing another closure of the same
// lambda. SpecConstr inlines `e(3)` through the known callable: the outer call
// `f(f(x))` reads the caller's `f` in its argument, and the callee's capture
// slot is that same local, so the argument must be cloned before the callee's
// captures are bound. Every inline mode and clone-inlining setting applies the
// increment the same number of times.
test "a closure inlined into a closure of its own lambda clones its arguments under the caller's captures" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { source: []const u8, dbg: []const u8 }{
        .{ .source =
        \\twice = |f| |x| f(f(x))
        \\
        \\main : U64
        \\main = {
        \\    e = twice(twice(|x| x + 1.U64))
        \\    r = e(3)
        \\    dbg r
        \\    r
        \\}
        , .dbg = "7" },
        .{ .source =
        \\twice = |f| |x| f(f(x))
        \\
        \\main : U64
        \\main = {
        \\    e = twice(twice(twice(|x| x * 3.U64)))
        \\    r = e(1)
        \\    dbg r
        \\    r
        \\}
        , .dbg = "6561" },
    };
    for (cases) |case| {
        inline for (.{ .none, .procedures, .wrappers, .wrappers_and_source_single_use }) |mode| {
            inline for (.{ .all_calls, .no_calls }) |clone_inlining| {
                // Source single-use inlining requires SpecConstr to inline no call.
                if (mode == .wrappers_and_source_single_use and clone_inlining == .all_calls) continue;
                var lowered = try lowerModuleWithOptions(allocator, case.source, mode, .{ .spec_constr_clone_inlining = clone_inlining });
                defer lowered.deinit(allocator);
                var run = try runLoweredWithHostEvents(allocator, &lowered.lowered);
                defer run.deinit(allocator);
                try std.testing.expectEqual(@as(usize, 1), run.events.len);
                switch (run.events[0]) {
                    .dbg => |msg| try std.testing.expectEqualStrings(case.dbg, msg),
                    .expect_failed, .crashed, .effect => return error.TestUnexpectedResult,
                }
            }
        }
    }
}

/// The number of length tests range proving hoisted to loop entries: each
/// reads its list's length in a statement the prover made.
fn hoistedLengthTestCount(lowered: *const lir.CheckedPipeline.LoweredProgram) usize {
    const store = &lowered.lir_result.store;
    var count: usize = 0;
    for (store.getCFStmts(), 0..) |stmt, index| {
        if (stmt != .assign_low_level) continue;
        if (stmt.assign_low_level.op != .list_len) continue;
        const id: LIR.CFStmtId = @fromBackingInt(@as(u32, @intCast(index)));
        if (store.stmtOrigin(id).kind == .range_prove) count += 1;
    }
    return count;
}

test "range proving: loops guarded by a hoisted length test observe what the unguarded loops do" {
    // Each walk stops at a bound that is not its list's length, and `show`
    // runs each on lists shorter than the bound, exactly as long, longer,
    // and empty, so both the guarded copy and the loop as written run, and
    // every out-of-bounds index takes its miss arm. `grow` appends to the
    // list it reads and `shrink` drops from it.
    const source =
        \\mark : List(U8), U64, U64 -> List(U8)
        \\mark = |list, start, step| {
        \\    var $i = start
        \\    var $out = list
        \\    while $i < 16 {
        \\        $out = match List.get($out, $i) {
        \\            Ok(old) => List.set($out, $i, old.bitwise_or(128)) ?? $out
        \\            Err(_) => List.append($out, 255)
        \\        }
        \\        $i = $i.plus_wrap(step)
        \\    }
        \\    $out
        \\}
        \\
        \\bump : List(U64), U64, U64 -> List(U64)
        \\bump = |list, i, limit| {
        \\    if i >= limit {
        \\        list
        \\    } else {
        \\        next = match List.get(list, i) {
        \\            Ok(old) => List.set(list, i, old + 1) ?? list
        \\            Err(_) => list
        \\        }
        \\        bump(next, i + 1, limit)
        \\    }
        \\}
        \\
        \\sum : List(U64), U64 -> U64
        \\sum = |list, limit| {
        \\    var $i = 0.U64
        \\    var $total = 0.U64
        \\    while $i < limit {
        \\        $total = $total + (List.get(list, $i) ?? 1000)
        \\        $i = $i + 1
        \\    }
        \\    $total
        \\}
        \\
        \\dot : List(U64), List(U64) -> U64
        \\dot = |xs, ys| {
        \\    count = List.len(xs)
        \\    var $i = 0.U64
        \\    var $total = 0.U64
        \\    while $i < count {
        \\        $total = $total + (List.get(xs, $i) ?? 0) * (List.get(ys, $i) ?? 7)
        \\        $i = $i + 1
        \\    }
        \\    $total
        \\}
        \\
        \\grow : List(U64), U64 -> List(U64)
        \\grow = |list, limit| {
        \\    var $i = 0.U64
        \\    var $out = list
        \\    while $i < limit {
        \\        $out = List.append($out, (List.get($out, $i) ?? 500) + 1)
        \\        $i = $i + 1
        \\    }
        \\    $out
        \\}
        \\
        \\shrink : List(U64), U64 -> U64
        \\shrink = |list, limit| {
        \\    var $i = 0.U64
        \\    var $rest = list
        \\    var $total = 0.U64
        \\    while $i < limit {
        \\        $total = $total + (List.get($rest, $i) ?? 100)
        \\        $rest = List.drop_last($rest, 1)
        \\        $i = $i + 1
        \\    }
        \\    $total
        \\}
        \\
        \\show : U64 -> U64
        \\show = |extra| {
        \\    dbg mark(List.repeat(1.U8, 10 + extra), 0, 3)
        \\    dbg mark(List.repeat(1.U8, extra), 1, 7)
        \\    dbg mark(List.repeat(1.U8, 4 + extra), 40, 7)
        \\    dbg bump(List.repeat(5.U64, 3 + extra), 0, 6)
        \\    dbg bump(List.repeat(5.U64, extra), 2, 6)
        \\    dbg sum(List.repeat(2.U64, 3 + extra), 5)
        \\    dbg sum(List.repeat(2.U64, extra), 5)
        \\    dbg dot(List.repeat(3.U64, 5 + extra), List.repeat(2.U64, 3 + extra * 2))
        \\    dbg dot(List.repeat(3.U64, extra), List.repeat(2.U64, extra))
        \\    dbg grow(List.repeat(9.U64, 2 + extra), 6)
        \\    dbg grow(List.repeat(9.U64, extra), 3)
        \\    dbg shrink(List.repeat(4.U64, 3 + extra), 5)
        \\    extra
        \\}
        \\
        \\main : U64
        \\main = show(0) + show(2) + show(3) + show(6) + show(16)
    ;
    const allocator = std.testing.allocator;

    var plain = try lowerModuleWithOptions(allocator, source, .wrappers, .{});
    defer plain.deinit(allocator);
    var proved = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .prove_ranges = true });
    defer proved.deinit(allocator);

    // `mark`, `bump`, `sum`, `dot` and `grow` each have a loop a length test
    // guards; `shrink` shortens its list, so its loop has none.
    try std.testing.expectEqual(@as(usize, 0), hoistedLengthTestCount(&plain.lowered));
    try std.testing.expectEqual(@as(usize, 5), hoistedLengthTestCount(&proved.lowered));

    var plain_run = try runLoweredWithHostEvents(allocator, &plain.lowered);
    defer plain_run.deinit(allocator);
    var proved_run = try runLoweredWithHostEvents(allocator, &proved.lowered);
    defer proved_run.deinit(allocator);

    try std.testing.expectEqual(eval.RuntimeHostEnv.Termination.returned, proved_run.termination);
    try std.testing.expectEqual(@as(usize, 60), proved_run.events.len);
    try expectRecordedRunsEqual(plain_run, proved_run);
}

/// The number of limit tests range proving hoisted to loop entries: each
/// compares in a statement the prover made.
fn hoistedLimitTestCount(lowered: *const lir.CheckedPipeline.LoweredProgram) usize {
    const store = &lowered.lir_result.store;
    var count: usize = 0;
    for (store.getCFStmts(), 0..) |stmt, index| {
        if (stmt != .assign_low_level) continue;
        if (stmt.assign_low_level.op != .num_is_lte) continue;
        const id: LIR.CFStmtId = @fromBackingInt(@as(u32, @intCast(index)));
        if (store.stmtOrigin(id).kind == .range_prove) count += 1;
    }
    return count;
}

test "range proving: a loop guarded by a hoisted limit test overflows where the unguarded loop does" {
    // `stride` keeps its counter below a literal and adds a step it never
    // changes. The first call passes the entry test and runs the copy
    // whose addition is proved exact. The second fails it, runs the loop
    // as written, and overflows on its first pass, after that pass's
    // `dbg`.
    const source =
        \\stride : U64, U64 -> U64
        \\stride = |start, step| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i < 1000 {
        \\        dbg $i
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + step
        \\    }
        \\    $acc
        \\}
        \\
        \\show : U64 -> U64
        \\show = |extra| {
        \\    dbg stride(extra, 400 + extra)
        \\    dbg stride(1000 + extra, 18446744073709551000)
        \\    dbg stride(990 + extra, 18446744073709551000)
        \\    extra
        \\}
        \\
        \\main : U64
        \\main = show(0) + show(1)
    ;
    const allocator = std.testing.allocator;

    var plain = try lowerModuleWithOptions(allocator, source, .wrappers, .{});
    defer plain.deinit(allocator);
    var proved = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .prove_ranges = true });
    defer proved.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), hoistedLimitTestCount(&plain.lowered));
    try std.testing.expectEqual(@as(usize, 1), hoistedLimitTestCount(&proved.lowered));

    var plain_run = try runLoweredWithHostEvents(allocator, &plain.lowered);
    defer plain_run.deinit(allocator);
    var proved_run = try runLoweredWithHostEvents(allocator, &proved.lowered);
    defer proved_run.deinit(allocator);

    // Three passes and a result, a result with no pass, then one pass
    // before the crash.
    try std.testing.expect(proved_run.termination != eval.RuntimeHostEnv.Termination.returned);
    try std.testing.expect(proved_run.events.len >= 6);
    try expectRecordedRunsEqual(plain_run, proved_run);
}

test "range proving: a countdown guarded by a hoisted test passes zero where the unguarded loop does" {
    // `down` keeps its counter above a local and subtracts a step it never
    // changes. The first call passes the entry test and runs the copy whose
    // subtraction is proved exact. The second and third fail it and run the
    // loop as written, which makes no pass and then two. The fourth fails
    // it too and passes zero on its second pass, after that pass's `dbg`.
    const source =
        \\down : U64, U64, U64 -> U64
        \\down = |start, step, floor| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i > floor {
        \\        dbg $i
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - step
        \\    }
        \\    $acc
        \\}
        \\
        \\show : U64 -> U64
        \\show = |extra| {
        \\    dbg down(20 + extra, 3, 5 + extra)
        \\    dbg down(4 + extra, 9, 5 + extra)
        \\    dbg down(20 + extra, 9, 5 + extra)
        \\    dbg down(16 + extra, 9, 5 + extra)
        \\    extra
        \\}
        \\
        \\main : U64
        \\main = show(0) + show(1)
    ;
    const allocator = std.testing.allocator;

    var plain = try lowerModuleWithOptions(allocator, source, .wrappers, .{});
    defer plain.deinit(allocator);
    var proved = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .prove_ranges = true });
    defer proved.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), hoistedLimitTestCount(&plain.lowered));
    try std.testing.expectEqual(@as(usize, 1), hoistedLimitTestCount(&proved.lowered));

    var plain_run = try runLoweredWithHostEvents(allocator, &plain.lowered);
    defer plain_run.deinit(allocator);
    var proved_run = try runLoweredWithHostEvents(allocator, &proved.lowered);
    defer proved_run.deinit(allocator);

    // Five passes and a result, a result with no pass, two passes and a
    // result, then two passes before the crash.
    try std.testing.expect(proved_run.termination != eval.RuntimeHostEnv.Termination.returned);
    try std.testing.expect(proved_run.events.len >= 12);
    try expectRecordedRunsEqual(plain_run, proved_run);
}

test "range proving: a product guarded by a hoisted limit test overflows where the unguarded loop does" {
    // `scale` keeps its counter below a literal and multiplies it by a
    // value it never changes. The first call passes the entry test and runs
    // the copy whose multiplication is proved exact. The second fails it
    // and runs the loop as written, which makes no pass. The third fails it
    // too and overflows on its first pass, after that pass's `dbg`.
    const source =
        \\scale : U64, U64 -> U64
        \\scale = |start, factor| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i < 1000 {
        \\        dbg $i
        \\        $acc = $acc.bitwise_xor($i * factor)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        \\
        \\show : U64 -> U64
        \\show = |extra| {
        \\    dbg scale(997 + extra, 5 + extra)
        \\    dbg scale(1000 + extra, 9223372036854775808)
        \\    dbg scale(998 + extra, 9223372036854775808)
        \\    extra
        \\}
        \\
        \\main : U64
        \\main = show(0) + show(1)
    ;
    const allocator = std.testing.allocator;

    var plain = try lowerModuleWithOptions(allocator, source, .wrappers, .{});
    defer plain.deinit(allocator);
    var proved = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .prove_ranges = true });
    defer proved.deinit(allocator);

    try std.testing.expectEqual(@as(usize, 0), hoistedLimitTestCount(&plain.lowered));
    try std.testing.expectEqual(@as(usize, 1), hoistedLimitTestCount(&proved.lowered));

    var plain_run = try runLoweredWithHostEvents(allocator, &plain.lowered);
    defer plain_run.deinit(allocator);
    var proved_run = try runLoweredWithHostEvents(allocator, &proved.lowered);
    defer proved_run.deinit(allocator);

    // Three passes and a result, a result with no pass, then one pass
    // before the crash.
    try std.testing.expect(proved_run.termination != eval.RuntimeHostEnv.Termination.returned);
    try std.testing.expect(proved_run.events.len >= 6);
    try expectRecordedRunsEqual(plain_run, proved_run);
}

test "issue 13416 List.sort_with and List.map fold layout-resolved matches under wrappers mode" {
    const allocator = std.testing.allocator;

    // `List.sort_with` on `Str` (item size <= 96 on both 32- and 64-bit)
    // must fold away `sort_wide` before LIR lowering even when SpecConstr runs
    // with `.all_calls` and `projectUnusedLoopResults` rewrites `sort_impl`.
    {
        const sort_source =
            \\main : U64
            \\main = {
            \\    sorted = List.sort_with(["b", "a", "c"], |a, b| a.order_relative_to(b))
            \\    List.len(sorted)
            \\}
        ;
        var lowered = try lowerModuleWithOptions(allocator, sort_source, .wrappers, .{ .list_in_place_map = true });
        defer lowered.deinit(allocator);

        const store = &lowered.lowered.lir_result.store;
        var size_checks: usize = 0;
        var quad_swap_procs: usize = 0;
        for (0..store.procSpecCount()) |i| {
            const proc: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(i)));
            if (store.getProcSpecImmediate(proc).body == .none) continue;
            if (store.procDebugName(proc)) |name| {
                if (std.mem.eql(u8, name, "quad_swap")) quad_swap_procs += 1;
            }
            const stmts = try procStmts(allocator, store, proc);
            defer allocator.free(stmts);
            for (stmts) |id| {
                const stmt = store.getCFStmtImmediate(id);
                if (stmt.* == .assign_low_level and stmt.assign_low_level.op == .list_item_size_at_most) size_checks += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 0), size_checks);
        try std.testing.expectEqual(@as(usize, 1), quad_swap_procs);
    }

    // `List.map` from `U64` to `Str` (non-interchangeable element layouts on
    // both widths) must fold away the in-place reuse arm before LIR lowering.
    {
        const map_source =
            \\main : U64
            \\main = {
            \\    mapped = List.map([1.U64, 2.U64, 3.U64], |n| n.to_str())
            \\    List.len(mapped)
            \\}
        ;
        var lowered = try lowerModuleWithOptions(allocator, map_source, .wrappers, .{ .list_in_place_map = true });
        defer lowered.deinit(allocator);

        const store = &lowered.lowered.lir_result.store;
        var reuse_checks: usize = 0;
        var reuse_casts: usize = 0;
        for (0..store.procSpecCount()) |i| {
            const proc: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(i)));
            if (store.getProcSpecImmediate(proc).body == .none) continue;
            const stmts = try procStmts(allocator, store, proc);
            defer allocator.free(stmts);
            for (stmts) |id| {
                const stmt = store.getCFStmtImmediate(id);
                if (stmt.* == .assign_low_level) {
                    if (stmt.assign_low_level.op == .list_map_can_reuse) reuse_checks += 1;
                    if (stmt.assign_low_level.op == .list_map_cast_unsafe) reuse_casts += 1;
                }
            }
        }
        try std.testing.expectEqual(@as(usize, 0), reuse_checks);
        try std.testing.expectEqual(@as(usize, 0), reuse_casts);
    }
}

// Issue 13413: matching the members of one lambda held at several
// instantiations must not repeat the equality work once per candidate
// pairing. Each list holds `n` closures of `make`'s lambda, and `apply_all` is
// instantiated at all three lists, so classifying its occurrences compares
// sets holding `n` members of one lambda on each side. With `mixed`, the
// closures alternate between two instances, capturing an `I64` or a `U8`, so
// some candidate pairings are unequal. Doubling `n` must at most about double
// the member trials and the type pairs compared; the second increase is at
// most twice the first.
fn repeatedMemberSource(allocator: std.mem.Allocator, n: usize, mixed: bool) (std.mem.Allocator.Error || std.Io.Writer.Error)![]u8 {
    var out: std.Io.Writer.Allocating = .init(allocator);
    errdefer out.deinit();
    const w = &out.writer;
    try w.writeAll(
        \\make = |k| |x| if k.to_str() == "" 0 else x
        \\
        \\apply_all = |fs, v| fs.fold(0.I64, |acc, f| acc + f(v))
        \\
        \\main : I64
        \\main = {
        \\
    );
    for (0..3) |list| {
        try w.print("    fs{d} = [", .{list});
        for (0..n) |i| {
            const suffix = if (mixed and i % 2 == 1) "U8" else "I64";
            try w.print("make({d}.{s}), ", .{ i + list, suffix });
        }
        try w.writeAll("]\n");
    }
    try w.writeAll(
        \\    total = apply_all(fs0, 1) + apply_all(fs1, 2) + apply_all(fs2, 3)
        \\    dbg total
        \\    total
        \\}
        \\
    );
    return out.toOwnedSlice();
}

fn expectMemberMatchingLinear(mixed: bool) TestError!void {
    const allocator = std.testing.allocator;
    const sizes = [_]usize{ 8, 16, 32 };
    var trials: [sizes.len]usize = undefined;
    var pairs: [sizes.len]usize = undefined;
    for (sizes, 0..) |n, index| {
        const source = try repeatedMemberSource(allocator, n, mixed);
        defer allocator.free(source);
        var specialized: postcheck.LambdaSolved.Instances.Census = .{};
        _ = try lambdaSolvedSetCensusInOrder(source, .none, .binding_groups, null, &specialized);
        trials[index] = specialized.member_trials;
        pairs[index] = specialized.compared_pairs;
    }
    const linear = trials[2] - trials[1] <= 2 * (trials[1] - trials[0]) + 2 and
        pairs[2] - pairs[1] <= 2 * (pairs[1] - pairs[0]) + 2;
    if (!linear) {
        std.debug.print("member trials at n = 8, 16, 32: {any}; compared pairs: {any}\n", .{ trials, pairs });
        return error.TestUnexpectedResult;
    }
}

test "lambda set instances: matching repeated equivalent members grows linearly" {
    try expectMemberMatchingLinear(false);
}

test "lambda set instances: matching members at two instances grows linearly" {
    try expectMemberMatchingLinear(true);
}

// `shrink` has one source call site inside `step`, and `step` is called twice
// from `main` with a known `Wrapped` value. Source single-use inlining runs
// SpecConstr without call inlining, so `step` stays one procedure and
// `shrink`'s body is lowered once in it.
test "a source single-use body whose owner is called twice is lowered once per owner" {
    const allocator = std.testing.allocator;
    const source =
        \\Payload : { xs : List(U64), ys : List(U64), n : U64 }
        \\
        \\Wrapped : [Wrapped(Payload), Missing]
        \\
        \\keep : Wrapped -> Wrapped
        \\keep = |wrapped| wrapped
        \\
        \\shrink : Payload -> Payload
        \\shrink = |payload| { xs: payload.xs.append(payload.n), ys: payload.ys.drop_last(1), n: payload.n }
        \\
        \\step : Wrapped, U8 -> Wrapped
        \\step = |wrapped, kind| match kind {
        \\    0 => keep(wrapped)
        \\    _ => match wrapped {
        \\        Wrapped(payload) => Wrapped(shrink(payload))
        \\        Missing => wrapped
        \\    }
        \\}
        \\
        \\main : U64 -> U64
        \\main = |n| {
        \\    first = step(Wrapped({ xs: List.repeat(1, n), ys: List.repeat(2, n), n }), U64.to_u8_wrap(n))
        \\    match step(first, U64.to_u8_wrap(n + 1)) {
        \\        Wrapped({ xs, ys, .. }) => List.len(xs) + List.len(ys)
        \\        Missing => 0
        \\    }
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .wrappers_and_source_single_use, .{ .spec_constr_clone_inlining = .no_calls });
    defer lowered.deinit(allocator);
}

/// Lower `source` as `--opt=speed` does, generate its LLVM module with `main`
/// as the only entrypoint, and return LLVM's O3-optimized textual IR.
fn issue12868OptimizedIr(allocator: Allocator, source: []const u8) TestError![]u8 {
    const llvm_compile = @import("llvm_compile");
    const bindings = llvm_compile.bindings;

    var lowered_source = try lowerModule(allocator, source, .wrappers);
    defer lowered_source.deinit(allocator);
    const lowered = &lowered_source.lowered;
    const main_proc = try rootProc(lowered);
    const arg_layouts = try mainProcArgLayouts(allocator, lowered);
    defer allocator.free(arg_layouts);
    const entrypoints = [_]llvm_compile.MonoLlvmCodeGen.Entrypoint{.{
        .symbol_name = "issue_12868_main",
        .proc = main_proc,
        .arg_layouts = arg_layouts,
        .ret_layout = lowered.lir_result.store.getProcSpec(main_proc).ret_layout,
    }};
    var bitcode = generate: {
        var codegen = llvm_compile.MonoLlvmCodeGen.initForLinkedObject(allocator, &lowered.lir_result.store, @import("builtin").target);
        defer codegen.deinit();
        codegen.layout_store = &lowered.lir_result.layouts;
        break :generate codegen.generateEntrypointModule("issue_12868", &entrypoints) catch return error.TestUnexpectedResult;
    };
    defer bitcode.deinit();

    bindings.initializeAllTargets();
    const bytes = std.mem.sliceAsBytes(bitcode.bitcode);
    const mem_buf = bindings.MemoryBuffer.createMemoryBufferWithMemoryRange(bytes.ptr, bytes.len, "issue_12868", bindings.Bool.False);
    defer mem_buf.dispose();
    const context = bindings.Context.create();
    defer context.dispose();
    var module: *bindings.Module = undefined;
    if (context.parseBitcodeInContext2(mem_buf, &module).toBool()) return error.TestUnexpectedResult;
    defer module.dispose();
    const triple = module.getTargetTriple();
    var target: *bindings.Target = undefined;
    var error_message: [*:0]const u8 = undefined;
    if (bindings.Target.getFromTriple(triple, &target, &error_message).toBool()) return error.TestUnexpectedResult;
    const machine = bindings.TargetMachine.create(target, triple, null, null, .Aggressive, .Default, .Default, true, true, .Default, null, false);
    defer machine.dispose();

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const dir_path = tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator) catch return error.TestUnexpectedResult;
    defer allocator.free(dir_path);
    const ir_path = try std.fmt.allocPrintSentinel(allocator, "{s}/optimized.ll", .{dir_path}, 0);
    defer allocator.free(ir_path);
    const emit_options = bindings.TargetMachine.EmitOptions{
        .is_debug = false,
        .ir_opt_level = .O3,
        .time_report_out = null,
        .tsan = false,
        .sancov = false,
        .lto = .None,
        .allow_fast_isel = false,
        .allow_machine_outliner = true,
        .asm_filename = null,
        .bin_filename = null,
        .llvm_ir_filename = ir_path.ptr,
        .bitcode_filename = null,
        .coverage = std.mem.zeroes(bindings.TargetMachine.EmitOptions.Coverage),
        .no_target_libcalls = false,
        .lower_memory_intrinsics_to_loops = false,
    };
    if (machine.emitToFile(module, &error_message, &emit_options)) return error.TestUnexpectedResult;
    return tmp.dir.readFileAlloc(std.testing.io, "optimized.ll", allocator, .unlimited) catch return error.TestUnexpectedResult;
}

/// The number of `llvm.memcpy` calls of at least `min_bytes` in the module's
/// one self-recursive function. LLVM writes textual IR with the host's text
/// line endings, so each line drops a trailing carriage return.
fn issue12868RecursiveFunctionCopies(ir: []const u8, min_bytes: u64) TestError!usize {
    var lines = std.mem.splitScalar(u8, ir, '\n');
    var name: []const u8 = "";
    var self_call_buf: [256]u8 = undefined;
    var self_call: []const u8 = "";
    var copies: usize = 0;
    var recursive = false;
    var found: ?usize = null;
    while (lines.next()) |raw_line| {
        const line = std.mem.trimEnd(u8, raw_line, "\r");
        if (std.mem.startsWith(u8, line, "define ")) {
            const at = std.mem.findScalar(u8, line, '@') orelse return error.TestUnexpectedResult;
            const paren = std.mem.findScalarPos(u8, line, at, '(') orelse return error.TestUnexpectedResult;
            name = line[at..paren];
            self_call = std.fmt.bufPrint(&self_call_buf, "{s}(", .{name}) catch return error.TestUnexpectedResult;
            copies = 0;
            recursive = false;
            continue;
        }
        if (name.len == 0) continue;
        if (std.mem.eql(u8, line, "}")) {
            if (recursive) {
                if (found != null) return error.TestUnexpectedResult;
                found = copies;
            }
            name = "";
            continue;
        }
        if (std.mem.find(u8, line, "call ") != null and std.mem.find(u8, line, self_call) != null) recursive = true;
        if (std.mem.find(u8, line, "@llvm.memcpy") == null) continue;
        const tail = ", i1 false)";
        const end = std.mem.find(u8, line, tail) orelse continue;
        const start = (std.mem.findLast(u8, line[0..end], "i64 ") orelse continue) + "i64 ".len;
        const len = std.fmt.parseInt(u64, line[start..end], 10) catch continue;
        if (len >= min_bytes) copies += 1;
    }
    return found orelse error.TestUnexpectedResult;
}

const issue12868Main =
    \\main : U64 -> Str
    \\main = |seed| {
    \\    q = (seed, seed + 1, seed + 2, seed + 3, seed + 4, seed + 5, seed + 6, seed + 7)
    \\    s = { pad: (q, q, q, q, q, q, q, q), now: seed }
    \\    Str.inspect((advance(s, seed + 10), s))
    \\}
;

// repro for https://github.com/roc-lang/roc/issues/12868
// A function whose body is `if c { a } else { b }` returns each branch's value
// the same way as the equivalent `if c { return a }` followed by `b`: the
// 512-byte payload of the record `advance` returns is copied into the return
// buffer once per path, not first into a stack temporary shared by both
// branches and then again into the return buffer.
test "issue 12868: an if/else body copies its large result no more than the early-return spelling" {
    const allocator = std.testing.allocator;
    const payload_bytes = 512;

    const if_else = try issue12868OptimizedIr(allocator,
        \\advance = |s, target| if target - s.now > 2 {
        \\    { ..advance({ ..s, now: s.now + 2 }, target), now: s.now.bitwise_xor(target) }
        \\} else {
        \\    { ..s, now: target }
        \\}
        \\
    ++ issue12868Main);
    defer allocator.free(if_else);
    const early_return = try issue12868OptimizedIr(allocator,
        \\advance = |s, target| {
        \\    if target - s.now > 2 {
        \\        return { ..advance({ ..s, now: s.now + 2 }, target), now: s.now.bitwise_xor(target) }
        \\    }
        \\    { ..s, now: target }
        \\}
        \\
    ++ issue12868Main);
    defer allocator.free(early_return);

    const if_else_copies = try issue12868RecursiveFunctionCopies(if_else, payload_bytes);
    const early_return_copies = try issue12868RecursiveFunctionCopies(early_return, payload_bytes);
    // The early-return spelling must still move its payload with a whole
    // `llvm.memcpy`; otherwise the counts no longer measure the copies.
    if (early_return_copies == 0 or if_else_copies > early_return_copies) {
        std.debug.print("payload-sized copies in optimized `advance`: if/else {d}, early return {d}\n", .{ if_else_copies, early_return_copies });
        return error.TestUnexpectedResult;
    }
}

/// Machine code and unwind coverage of one object, for comparing the same
/// LLVM module compiled with and without `uwtable`.
const UnwindObjectSummary = struct {
    /// Every executable section's bytes, in section order.
    code: []u8,
    /// Functions the object defines.
    functions: usize,
    /// Functions with an unwind entry: compact unwind entries with a nonzero
    /// encoding in Mach-O, `.eh_frame` FDEs in ELF.
    unwind_entries: usize,

    fn deinit(self: *UnwindObjectSummary, allocator: Allocator) void {
        allocator.free(self.code);
    }
};

fn objectInt(comptime T: type, bytes: []const u8, offset: usize) TestError!T {
    if (offset + @sizeOf(T) > bytes.len) return error.TestUnexpectedResult;
    return std.mem.readInt(T, bytes[offset..][0..@sizeOf(T)], .little);
}

fn objectSlice(bytes: []const u8, offset: u64, len: u64) TestError![]const u8 {
    if (offset > bytes.len or len > bytes.len - offset) return error.TestUnexpectedResult;
    return bytes[@intCast(offset)..@intCast(offset + len)];
}

fn cString(bytes: []const u8, offset: usize) TestError![]const u8 {
    if (offset >= bytes.len) return error.TestUnexpectedResult;
    const end = std.mem.findScalarPos(u8, bytes, offset, 0) orelse return error.TestUnexpectedResult;
    return bytes[offset..end];
}

fn fixedName(bytes: []const u8) []const u8 {
    return bytes[0 .. std.mem.findScalar(u8, bytes, 0) orelse bytes.len];
}

/// Summarize a relocatable 64-bit Mach-O object: its `__text` bytes, the
/// functions its symbol table defines there, and its `__compact_unwind`
/// entries.
fn summarizeMachO(allocator: Allocator, bytes: []const u8) TestError!UnwindObjectSummary {
    if (try objectInt(u32, bytes, 0) != 0xfeedfacf) return error.TestUnexpectedResult;
    const command_count = try objectInt(u32, bytes, 16);
    var text_ordinal: ?u8 = null;
    var text: ?[]const u8 = null;
    var compact_unwind: ?[]const u8 = null;
    var eh_frame: ?struct { bytes: []const u8, addr: u64 } = null;
    var symtab: ?struct { symoff: u32, nsyms: u32, stroff: u32, strsize: u32 } = null;
    var section_ordinal: u8 = 0;
    var cursor: usize = 32;
    for (0..command_count) |_| {
        const cmd = try objectInt(u32, bytes, cursor);
        const cmdsize = try objectInt(u32, bytes, cursor + 4);
        switch (cmd) {
            0x19 => { // LC_SEGMENT_64
                const nsects = try objectInt(u32, bytes, cursor + 64);
                for (0..nsects) |i| {
                    const section = cursor + 72 + i * 80;
                    section_ordinal += 1;
                    const sectname = fixedName(try objectSlice(bytes, section, 16));
                    const segname = fixedName(try objectSlice(bytes, section + 16, 16));
                    const size = try objectInt(u64, bytes, section + 40);
                    const offset = try objectInt(u32, bytes, section + 48);
                    if (std.mem.eql(u8, segname, "__TEXT") and std.mem.eql(u8, sectname, "__text")) {
                        text_ordinal = section_ordinal;
                        text = try objectSlice(bytes, offset, size);
                    } else if (std.mem.eql(u8, segname, "__LD") and std.mem.eql(u8, sectname, "__compact_unwind")) {
                        compact_unwind = try objectSlice(bytes, offset, size);
                    } else if (std.mem.eql(u8, segname, "__TEXT") and std.mem.eql(u8, sectname, "__eh_frame")) {
                        eh_frame = .{ .bytes = try objectSlice(bytes, offset, size), .addr = try objectInt(u64, bytes, section + 32) };
                    }
                }
            },
            0x2 => symtab = .{ // LC_SYMTAB
                .symoff = try objectInt(u32, bytes, cursor + 8),
                .nsyms = try objectInt(u32, bytes, cursor + 12),
                .stroff = try objectInt(u32, bytes, cursor + 16),
                .strsize = try objectInt(u32, bytes, cursor + 20),
            },
            else => {},
        }
        cursor += cmdsize;
    }
    const text_bytes = text orelse return error.TestUnexpectedResult;
    const table = symtab orelse return error.TestUnexpectedResult;
    const strings = try objectSlice(bytes, table.stroff, table.strsize);

    // A function has unwind information when a compact unwind entry with a
    // nonzero encoding or an `__eh_frame` FDE starts at its address. LLVM
    // describes some functions only with an FDE, from which the linker builds
    // their compact unwind entries.
    var covered = std.AutoHashMap(u64, void).init(allocator);
    defer covered.deinit();
    if (compact_unwind) |entries| {
        if (entries.len % 32 != 0) return error.TestUnexpectedResult;
        var offset: usize = 0;
        while (offset < entries.len) : (offset += 32) {
            if (try objectInt(u32, entries, offset + 12) != 0) try covered.put(try objectInt(u64, entries, offset), {});
        }
    }
    if (eh_frame) |frames| try collectFdeStarts(frames.bytes, frames.addr, &covered);

    var functions: usize = 0;
    var unwind_entries: usize = 0;
    for (0..table.nsyms) |i| {
        const entry = table.symoff + i * 16;
        const n_type = (try objectSlice(bytes, entry + 4, 1))[0];
        const n_sect = (try objectSlice(bytes, entry + 5, 1))[0];
        const is_stab = n_type & 0xe0 != 0;
        const in_section = n_type & 0x0e == 0x0e;
        if (is_stab or !in_section or n_sect != text_ordinal.?) continue;
        // `ltmp<n>` marks a section start, not a function.
        if (std.mem.startsWith(u8, try cString(strings, try objectInt(u32, bytes, entry)), "ltmp")) continue;
        functions += 1;
        if (covered.contains(try objectInt(u64, bytes, entry + 8))) unwind_entries += 1;
    }
    return .{ .code = try allocator.dupe(u8, text_bytes), .functions = functions, .unwind_entries = unwind_entries };
}

fn readUleb(bytes: []const u8, cursor: *usize) TestError!u64 {
    var result: u64 = 0;
    var shift: u6 = 0;
    while (true) {
        if (cursor.* >= bytes.len) return error.TestUnexpectedResult;
        const byte = bytes[cursor.*];
        cursor.* += 1;
        result |= @as(u64, byte & 0x7f) << shift;
        if (byte & 0x80 == 0) return result;
        shift = std.math.add(u6, shift, 7) catch return error.TestUnexpectedResult;
    }
}

/// Add the start address of every FDE in a Mach-O object's `__eh_frame`
/// (at `section_addr`) to `starts`. FDE start addresses are PC-relative
/// (`DW_EH_PE_pcrel`) 8-byte or signed 4-byte values, as each CIE says, and
/// the object holds the resolved differences.
fn collectFdeStarts(frames: []const u8, section_addr: u64, starts: *std.AutoHashMap(u64, void)) TestError!void {
    const PcEncoding = enum { pcrel_absptr, pcrel_sdata4 };
    var cie_encodings = std.AutoHashMap(usize, PcEncoding).init(starts.allocator);
    defer cie_encodings.deinit();
    var at: usize = 0;
    while (at + 8 <= frames.len) {
        const len = try objectInt(u32, frames, at);
        if (len == 0) break;
        const id_at = at + 4;
        const id = try objectInt(u32, frames, id_at);
        if (id == 0) {
            var cursor = id_at + 5; // id, version
            const augmentation = try cString(frames, cursor);
            cursor += augmentation.len + 1;
            _ = try readUleb(frames, &cursor); // code alignment
            _ = try readUleb(frames, &cursor); // data alignment (its sign is irrelevant here)
            _ = try readUleb(frames, &cursor); // return address register
            if (!std.mem.eql(u8, augmentation, "zR")) return error.TestUnexpectedResult;
            _ = try readUleb(frames, &cursor); // augmentation data length
            const encoding: PcEncoding = switch ((try objectSlice(frames, cursor, 1))[0]) {
                0x10 => .pcrel_absptr,
                0x1b => .pcrel_sdata4,
                else => return error.TestUnexpectedResult,
            };
            try cie_encodings.put(at, encoding);
        } else {
            const cie_at = std.math.sub(usize, id_at, id) catch return error.TestUnexpectedResult;
            const encoding = cie_encodings.get(cie_at) orelse return error.TestUnexpectedResult;
            const pc_at = id_at + 4;
            const delta: i64 = switch (encoding) {
                .pcrel_absptr => @bitCast(try objectInt(u64, frames, pc_at)),
                .pcrel_sdata4 => @as(i32, @bitCast(try objectInt(u32, frames, pc_at))),
            };
            try starts.put(@bitCast(@as(i64, @bitCast(section_addr + pc_at)) +% delta), {});
        }
        at += 4 + len;
    }
}

/// Summarize a relocatable 64-bit ELF object: its executable sections'
/// bytes, the functions its symbol table defines, and its `.eh_frame` FDEs.
fn summarizeElf(allocator: Allocator, bytes: []const u8) TestError!UnwindObjectSummary {
    if (!std.mem.eql(u8, try objectSlice(bytes, 0, 4), "\x7fELF")) return error.TestUnexpectedResult;
    const shoff = try objectInt(u64, bytes, 0x28);
    const shnum = try objectInt(u16, bytes, 0x3c);
    const shstrndx = try objectInt(u16, bytes, 0x3e);
    const SectionHeader = struct { name: u32, kind: u32, flags: u64, offset: u64, size: u64, link: u32 };
    const sectionHeader = struct {
        fn read(object: []const u8, base_offset: u64, index: usize) TestError!SectionHeader {
            const at: usize = @intCast(base_offset + index * 64);
            return .{
                .name = try objectInt(u32, object, at),
                .kind = try objectInt(u32, object, at + 4),
                .flags = try objectInt(u64, object, at + 8),
                .offset = try objectInt(u64, object, at + 24),
                .size = try objectInt(u64, object, at + 32),
                .link = try objectInt(u32, object, at + 40),
            };
        }
    }.read;
    const names_header = try sectionHeader(bytes, shoff, shstrndx);
    const names = try objectSlice(bytes, names_header.offset, names_header.size);

    var code = std.ArrayList(u8).empty;
    errdefer code.deinit(allocator);
    var functions: usize = 0;
    var unwind_entries: usize = 0;
    for (0..shnum) |index| {
        const header = try sectionHeader(bytes, shoff, index);
        const name = try cString(names, header.name);
        if (header.flags & 0x4 != 0) { // SHF_EXECINSTR
            try code.appendSlice(allocator, try objectSlice(bytes, header.offset, header.size));
        } else if (header.kind == 2) { // SHT_SYMTAB
            const symbols = try objectSlice(bytes, header.offset, header.size);
            var at: usize = 0;
            while (at + 24 <= symbols.len) : (at += 24) {
                const info = symbols[at + 4];
                const shndx = try objectInt(u16, symbols, at + 6);
                if (info & 0xf == 2 and shndx != 0) functions += 1; // defined STT_FUNC
            }
        } else if (std.mem.eql(u8, name, ".eh_frame")) {
            const records = try objectSlice(bytes, header.offset, header.size);
            var at: usize = 0;
            while (at + 8 <= records.len) {
                const len = try objectInt(u32, records, at);
                if (len == 0) break;
                if (try objectInt(u32, records, at + 4) != 0) unwind_entries += 1; // FDE, not CIE
                at += 4 + len;
            }
        }
    }
    return .{ .code = try code.toOwnedSlice(allocator), .functions = functions, .unwind_entries = unwind_entries };
}

const ObjectFormat = enum { macho, elf };

/// Compile `bitcode` to a relocatable object for its own target triple,
/// optionally with `uwtable` removed from every function first, and summarize
/// the result.
fn compileUnwindObject(
    allocator: Allocator,
    bitcode: []const u32,
    strip_uwtable: bool,
    format: ObjectFormat,
) TestError!UnwindObjectSummary {
    const bindings = @import("llvm_compile").bindings;
    bindings.initializeAllTargets();
    const bytes = std.mem.sliceAsBytes(bitcode);
    const mem_buf = bindings.MemoryBuffer.createMemoryBufferWithMemoryRange(bytes.ptr, bytes.len, "unwind_tables", bindings.Bool.False);
    defer mem_buf.dispose();
    const context = bindings.Context.create();
    defer context.dispose();
    var module: *bindings.Module = undefined;
    if (context.parseBitcodeInContext2(mem_buf, &module).toBool()) return error.TestUnexpectedResult;
    defer module.dispose();

    // A real build merges the builtins, which cannot unwind, into this
    // module, so LLVM proves that functions calling only builtins (such as
    // the reference-counting helpers) cannot unwind either, and gives them no
    // unwind entry unless they ask for one. Declaring the builtins `nounwind`
    // gives LLVM the same knowledge here.
    const nounwind_kind = bindings.getEnumAttributeKindForName("nounwind", "nounwind".len);
    const uwtable_kind = bindings.getEnumAttributeKindForName("uwtable", "uwtable".len);
    if (nounwind_kind == 0 or uwtable_kind == 0) return error.TestUnexpectedResult;
    const nounwind = context.createEnumAttribute(nounwind_kind, 0);
    var function = module.getFirstFunction();
    while (function) |f| : (function = f.getNextFunction()) {
        var name_len: usize = 0;
        const name = f.getName(&name_len)[0..name_len];
        if (f.isDeclaration().toBool()) {
            if (std.mem.startsWith(u8, name, "roc_builtins_")) f.addAttributeAtIndex(bindings.attribute_function_index, nounwind);
        } else if (strip_uwtable) {
            f.removeEnumAttributeAtIndex(bindings.attribute_function_index, uwtable_kind);
        }
    }

    const triple = module.getTargetTriple();
    var target: *bindings.Target = undefined;
    var error_message: [*:0]const u8 = undefined;
    if (bindings.Target.getFromTriple(triple, &target, &error_message).toBool()) return error.TestUnexpectedResult;
    const machine = bindings.TargetMachine.create(target, triple, null, null, .Aggressive, .PIC, .Default, true, true, .Default, null, false);
    defer machine.dispose();
    const emit_options = bindings.TargetMachine.EmitOptions{
        .is_debug = false,
        .ir_opt_level = .O3,
        .time_report_out = null,
        .tsan = false,
        .sancov = false,
        .lto = .None,
        .allow_fast_isel = false,
        .allow_machine_outliner = true,
        .asm_filename = null,
        .bin_filename = null,
        .llvm_ir_filename = null,
        .bitcode_filename = null,
        .coverage = std.mem.zeroes(bindings.TargetMachine.EmitOptions.Coverage),
        .no_target_libcalls = false,
        .lower_memory_intrinsics_to_loops = false,
    };
    var object_ptr: [*]u8 = undefined;
    var object_len: usize = 0;
    if (machine.emitObjectToMemory(module, &error_message, &emit_options, &object_ptr, &object_len)) return error.TestUnexpectedResult;
    defer bindings.TargetMachine.freeEmittedObject(object_ptr);
    const object = object_ptr[0..object_len];
    return switch (format) {
        .macho => summarizeMachO(allocator, object),
        .elf => summarizeElf(allocator, object),
    };
}

test "LLVM unwind tables cover every generated function without changing its instructions" {
    // Issue 13610: debuggers, crash reporters and sampling profilers unwind
    // through Roc code from its unwind tables. The program has Roc
    // procedures, their fast-convention bodies and an out-of-line
    // reference-counting helper that drops the list of strings. It passes no
    // arguments on the stack and is compiled for speed, so having unwind
    // entries leaves LLVM's choices unchanged (see `addUnwindTableAttr`).
    const allocator = std.testing.allocator;
    const llvm_compile = @import("llvm_compile");
    const source =
        \\fib : U64 -> U64
        \\fib = |n| if n < 2 n else fib(n - 1) + fib(n - 2)
        \\
        \\main : U64 -> Str
        \\main = |n| {
        \\    text = Str.join_with(List.repeat("alpha beta", n + 3), " ")
        \\    count = text.split_on(" ").keep_if(|w| !w.is_empty()).len()
        \\    "${fib(n + 20).to_str()} ${count.to_str()}"
        \\}
    ;
    var lowered_source = try lowerModule(allocator, source, .wrappers);
    defer lowered_source.deinit(allocator);
    const lowered = &lowered_source.lowered;
    const main_proc = try rootProc(lowered);
    const arg_layouts = try mainProcArgLayouts(allocator, lowered);
    defer allocator.free(arg_layouts);
    const entrypoints = [_]llvm_compile.MonoLlvmCodeGen.Entrypoint{.{
        .symbol_name = "issue_13610_main",
        .proc = main_proc,
        .arg_layouts = arg_layouts,
        .ret_layout = lowered.lir_result.store.getProcSpec(main_proc).ret_layout,
    }};

    const targets = [_]std.Target.Query{
        .{ .cpu_arch = .aarch64, .os_tag = .macos },
        .{ .cpu_arch = .x86_64, .os_tag = .macos },
        .{ .cpu_arch = .aarch64, .os_tag = .linux },
        .{ .cpu_arch = .x86_64, .os_tag = .linux },
    };
    for (targets) |query| {
        const target = std.zig.system.resolveTargetQuery(std.testing.io, query) catch return error.TestUnexpectedResult;
        var bitcode = generate: {
            var codegen = llvm_compile.MonoLlvmCodeGen.initForLinkedObject(allocator, &lowered.lir_result.store, target);
            defer codegen.deinit();
            codegen.layout_store = &lowered.lir_result.layouts;
            break :generate codegen.generateEntrypointModule("issue_13610", &entrypoints) catch return error.TestUnexpectedResult;
        };
        defer bitcode.deinit();

        const format: ObjectFormat = if (query.os_tag.? == .macos) .macho else .elf;
        var with_tables = try compileUnwindObject(allocator, bitcode.bitcode, false, format);
        defer with_tables.deinit(allocator);
        var without_tables = try compileUnwindObject(allocator, bitcode.bitcode, true, format);
        defer without_tables.deinit(allocator);

        errdefer std.debug.print("{s}-{s}: {d} functions, {d} unwind entries ({d} without uwtable), code {s}\n", .{
            @tagName(query.cpu_arch.?),
            @tagName(query.os_tag.?),
            with_tables.functions,
            with_tables.unwind_entries,
            without_tables.unwind_entries,
            if (std.mem.eql(u8, with_tables.code, without_tables.code)) "identical" else "different",
        });
        try std.testing.expect(with_tables.functions > 0);
        // Every function has an unwind entry, which the reference-counting
        // helpers lack without the attribute.
        try std.testing.expectEqual(with_tables.functions, with_tables.unwind_entries);
        try std.testing.expect(without_tables.unwind_entries < with_tables.unwind_entries);
        // The attribute adds unwind metadata only.
        try std.testing.expectEqualSlices(u8, without_tables.code, with_tables.code);
    }
}

test "List.keep_if over a unique seamless slice keeps its list_owned_unique query check-free" {
    const allocator = std.testing.allocator;
    const source =
        \\main : U64 -> List(Str)
        \\main = |n| {
        \\    var $strs = List.with_capacity(n + 4)
        \\    for i in (0.U64).until(n + 4) {
        \\        word = if i % 2 == 0 "drop" else "keep"
        \\        $strs = $strs.append("${word} heap string ${i.to_str()} padded out to stay on the heap")
        \\    }
        \\    swapped = $strs.drop_first(1).swap(0, 0) ?? []
        \\    swapped.keep_if(|s| s.starts_with("keep"))
        \\}
    ;

    var lowered = try lowerModuleWithOptions(allocator, source, .wrappers, .{
        .tag_reachability = true,
        .prove_ranges = true,
    });
    defer lowered.deinit(allocator);

    const store = &lowered.lowered.lir_result.store;
    var checked: usize = 0;
    var check_free: usize = 0;
    for (0..store.procSpecCount()) |index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;
        var stmts = try lir.BodyClone.ReachableStmts.init(store, body);
        defer stmts.deinit();
        while (try stmts.next()) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .assign_low_level or stmt.assign_low_level.op != .list_owned_unique) continue;
            if (store.stmtRowOrDefault(stmt.assign_low_level.extra).unique_args == 0) {
                checked += 1;
            } else {
                check_free += 1;
            }
        }
    }
    try std.testing.expect(check_free >= 1);
    try std.testing.expectEqual(@as(usize, 0), checked);
}

/// How many reachable switches a loop pays for on every pass: the switches on
/// a control-flow cycle, and every switch in a procedure called from one. A
/// recursive procedure is a loop too, so all of its switches count. A switch
/// that only runs before, between, or after loops does not count.
fn perPassSwitchCount(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) TestError!usize {
    const store = &lowered.lir_result.store;

    var reachable = try procsReachableFrom(allocator, lowered, &.{try rootProc(lowered)});
    defer reachable.deinit(allocator);

    var per_pass_switches = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer per_pass_switches.deinit();
    var per_pass_calls = std.ArrayList(LIR.LirProcSpecId).empty;
    defer per_pass_calls.deinit(allocator);

    for (reachable.items) |proc_id| {
        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        var callees = try procsReachableFrom(allocator, lowered, calls);
        defer callees.deinit(allocator);
        if (std.mem.findScalar(LIR.LirProcSpecId, callees.items, proc_id) != null) {
            try per_pass_calls.append(allocator, proc_id);
        }

        const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;
        var join_bodies = collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId).init(allocator);
        defer join_bodies.deinit();
        var joins = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, allocator);
        defer joins.deinit();
        while (try joins.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .join) try join_bodies.put(stmt.join.id, stmt.join.body);
        }

        var stmts = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, allocator);
        defer stmts.deinit();
        while (try stmts.next()) |stmt_id| {
            switch (store.getCFStmt(stmt_id)) {
                .switch_stmt, .switch_initialized_payload => if (try stmtCanRunAgain(allocator, store, &join_bodies, stmt_id)) {
                    try per_pass_switches.put(stmt_id, {});
                },
                .assign_call => |call| if (try stmtCanRunAgain(allocator, store, &join_bodies, stmt_id)) {
                    try per_pass_calls.append(allocator, call.proc);
                },
                .init_uninitialized,
                .assign_ref,
                .assign_literal,
                .assign_call_erased,
                .assign_packed_erased_fn,
                .assign_low_level,
                .assign_list,
                .assign_struct,
                .assign_tag,
                .store_struct,
                .store_tag,
                .set_local,
                .dyn,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                => {},
            }
        }
    }

    var per_pass_procs = try procsReachableFrom(allocator, lowered, per_pass_calls.items);
    defer per_pass_procs.deinit(allocator);
    for (per_pass_procs.items) |proc_id| {
        const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;
        var stmts = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, allocator);
        defer stmts.deinit();
        while (try stmts.next()) |stmt_id| {
            switch (store.getCFStmt(stmt_id)) {
                .switch_stmt, .switch_initialized_payload => try per_pass_switches.put(stmt_id, {}),
                .init_uninitialized,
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
                .dyn,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .incref,
                .decref,
                .decref_if_initialized,
                .free,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .ret,
                .crash,
                => {},
            }
        }
    }
    return per_pass_switches.count();
}

/// `roots` and every procedure they call, directly or not, each once.
fn procsReachableFrom(
    allocator: Allocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    roots: []const LIR.LirProcSpecId,
) TestError!std.ArrayList(LIR.LirProcSpecId) {
    var work = std.ArrayList(LIR.LirProcSpecId).empty;
    defer work.deinit(allocator);
    try work.appendSlice(allocator, roots);
    var visited = collections.DenseMap(LIR.LirProcSpecId, void).init(allocator);
    defer visited.deinit();

    var reachable = std.ArrayList(LIR.LirProcSpecId).empty;
    errdefer reachable.deinit(allocator);
    while (work.pop()) |proc_id| {
        const entry = try visited.getOrPut(proc_id);
        if (entry.found_existing) continue;
        try reachable.append(allocator, proc_id);
        const calls = try collectAssignCallProcs(allocator, lowered, proc_id);
        defer allocator.free(calls);
        try work.appendSlice(allocator, calls);
    }
    return reachable;
}

/// Whether control can return to `start` after running it, following each jump
/// into the body of the join it names.
fn stmtCanRunAgain(
    allocator: Allocator,
    store: *const lir.LirStore,
    join_bodies: *const collections.DenseMap(LIR.JoinPointId, LIR.CFStmtId),
    start: LIR.CFStmtId,
) TestError!bool {
    var work = std.ArrayList(LIR.CFStmtId).empty;
    defer work.deinit(allocator);
    var visited = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
    defer visited.deinit();

    var current = start;
    while (true) {
        const stmt = store.getCFStmt(current);
        if (stmt == .jump) {
            try work.append(allocator, join_bodies.get(stmt.jump.target) orelse return error.TestUnexpectedResult);
        } else {
            // A join's body runs only when something jumps to it, and a
            // switch's continuation only when an arm reaches it.
            try lir.BodyClone.appendSuccessorsInOrder(store, &work, current, allocator, .{
                .switch_edges = .arms_only,
                .join_body = false,
            });
        }
        current = while (work.pop()) |next| {
            const entry = try visited.getOrPut(next);
            if (!entry.found_existing) break next;
        } else return false;
        if (current == start) return true;
    }
}

/// Require that `source`'s loop branches no more often per pass than
/// `stateless_source`'s, a loop over the same list that carries no state tag.
fn expectNoPerPassStateTests(name: []const u8, source: []const u8, stateless_source: []const u8) TestError!void {
    const allocator = std.testing.allocator;
    var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .tag_reachability = true });
    defer optimized.deinit(allocator);
    var stateless = try lowerModuleWithOptions(allocator, stateless_source, .wrappers, .{ .tag_reachability = true });
    defer stateless.deinit(allocator);

    try expectLoweredIterChainAllocatesNothing(allocator, &optimized.lowered);

    // The stateless loop's one switch per pass is its end-of-list test.
    try std.testing.expectEqual(@as(usize, 1), try perPassSwitchCount(allocator, &stateless.lowered));
    const actual = try perPassSwitchCount(allocator, &optimized.lowered);
    if (actual > 1) {
        std.debug.print("{s}: {d} switches per pass, expected at most 1\n", .{ name, actual });
        return error.TestUnexpectedResult;
    }
}

const issue_13164_stateless_loop =
    \\main : List(I64) -> I64
    \\main = |list| {
    \\    var $sum = 0
    \\    for x in list {
    \\        $sum = $sum * 10 + x
    \\    }
    \\    $sum
    \\}
;

// Repro for https://github.com/roc-lang/roc/issues/13164: every jump back to
// the top of a fused `Iter.append` loop knows which phase the iterator is in,
// so the loop over the list tests only for the end of the list, and each
// appended item runs the body once after it.
test "issue 13164 a fused Iter.append loop tests no iterator phase per pass" {
    try expectNoPerPassStateTests("one append",
        \\main : List(I64) -> I64
        \\main = |list| {
        \\    var $sum = 0
        \\    for x in list.iter().append(2) {
        \\        $sum = $sum * 10 + x
        \\    }
        \\    $sum
        \\}
    , issue_13164_stateless_loop);
}

test "issue 13164 a fused chain of two Iter.append calls tests no iterator phase per pass" {
    try expectNoPerPassStateTests("two appends",
        \\main : List(I64) -> I64
        \\main = |list| {
        \\    var $sum = 0
        \\    for x in list.iter().append(2).append(7) {
        \\        $sum = $sum * 10 + x
        \\    }
        \\    $sum
        \\}
    , issue_13164_stateless_loop);
}

// The same rule applies to state no iterator carries: a "first time through"
// flag is known at every jump, so the loop is a first pass and then the rest.
test "issue 13164 a first-pass flag is not tested on every pass" {
    try expectNoPerPassStateTests("first-pass flag",
        \\main : List(I64) -> I64
        \\main = |list| {
        \\    var $sum = 0
        \\    var $first = True
        \\    for x in list {
        \\        if $first {
        \\            $first = False
        \\        } else {
        \\            $sum = $sum * 10
        \\        }
        \\        $sum = $sum + x
        \\    }
        \\    $sum
        \\}
    , issue_13164_stateless_loop);
}

const issue_13871_makers =
    \\pick : List(U64), U64 -> Iter(U64)
    \\pick = |list, k|
    \\    if k.bitwise_and(1) == 0 {
    \\        list.iter().map(|x| x.bitwise_xor(k))
    \\    } else {
    \\        list.iter().keep_if(|x| x.bitwise_and(k) != 0)
    \\    }
    \\
    \\pick_deep : List(U64), U64 -> Iter(U64)
    \\pick_deep = |list, k|
    \\    if k == 0 {
    \\        list.iter().map(|x| x + 1)
    \\    } else if k == 1 {
    \\        list.iter().keep_if(|x| x > 2)
    \\    } else {
    \\        match k {
    \\            2 => list.iter().map(|x| x * 3)
    \\            3 => list.iter().keep_if(|x| x < 4).map(|x| x + 100)
    \\            _ => list.iter()
    \\        }
    \\    }
    \\
    \\total : Iter(U64) -> U64
    \\total = |it| it.fold(0, |a, b| a * 3 + b)
    \\
    \\
;

// Each iterator is built in one of several branches that call different
// functions for its items, so the loop that consumes it can only be a plain
// loop if the branches are taken before it rather than on every item.
test "issue 13871 an iterator chosen by a branch is consumed by loops that call nothing" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, source: []const u8 }{
        .{ .name = "argument of a call", .source =
        \\main : List(U64), U64 -> U64
        \\main = |list, k| total(pick(list, k))
        },
        .{ .name = "receiver of a method chain", .source =
        \\main : List(U64), U64 -> U64
        \\main = |list, k| pick_deep(list, k).keep_if(|x| x != 3).fold(0, |a, b| a * 3 + b)
        },
        .{ .name = "named, then consumed twice", .source =
        \\main : List(U64), U64 -> U64
        \\main = |list, k| {
        \\    it = pick(list, k)
        \\    it.fold(1, |a, b| a + b) * it.keep_if(|x| x > 2).fold(1, |a, b| a + b)
        \\}
        },
        .{ .name = "named, then consumed by a for loop", .source =
        \\main : List(U64), U64 -> U64
        \\main = |list, k| {
        \\    it = pick(list, k)
        \\    n = it.keep_if(|x| x > 1).fold(0, |a, _| a + 1)
        \\    var $s = 0
        \\    for x in it {
        \\        $s = $s + x
        \\    }
        \\    n * 1000 + $s
        \\}
        },
        .{ .name = "a second branch around the first", .source =
        \\chosen : Iter(U64), U64, List(U64) -> U64
        \\chosen = |it, k, list| {
        \\    either = if k > 1 { it } else { list.iter().map(|x| x + k) }
        \\    either.keep_if(|x| x > 1).fold(0, |a, b| a * 2 + b)
        \\}
        \\
        \\main : List(U64), U64 -> U64
        \\main = |list, k| chosen(pick(list, k + 1), k, list)
        },
        .{ .name = "a custom iterator whose state holds an iterator", .source =
        \\deltas : Iter(U64) -> Iter(U64)
        \\deltas = |items| Iter.custom((items, 0), Err(Unknown), delta_step)
        \\
        \\delta_step : (Iter(U64), U64) -> Try((U64, (Iter(U64), U64)), [NoMore])
        \\delta_step = |(rest, previous)|
        \\    match rest.next() {
        \\        One({ item, rest: after }) => Ok((item.bitwise_xor(previous), (after, item)))
        \\        Skip({ rest: after }) => delta_step((after, previous))
        \\        Done => Err(NoMore)
        \\    }
        \\
        \\main : List(U64), U64 -> U64
        \\main = |list, k| deltas(list.iter().keep_if(|x| x > k)).fold(0, |a, b| a * 3 + b)
        },
        .{ .name = "a custom iterator that skips items with a loop and returns from it", .source =
        \\from : Iter(U64), U64 -> Iter(U64)
        \\from = |items, k| Iter.custom(items, Err(Unknown), |start| {
        \\    var $rest = start
        \\    while Bool.True {
        \\        match $rest.next() {
        \\            One({ item, rest }) => {
        \\                if item > k { return Ok((item, rest)) }
        \\                $rest = rest
        \\            }
        \\            Skip({ rest }) => { $rest = rest }
        \\            Done => { return Err(NoMore) }
        \\        }
        \\    }
        \\})
        \\
        \\main : List(U64), U64 -> U64
        \\main = |list, k| from(list.iter().map(|x| x * 3), k).fold(0, |a, b| a * 3 + b)
        },
        .{ .name = "a custom iterator whose recursive step returns early", .source =
        \\from : Iter(U64), U64 -> Iter(U64)
        \\from = |items, k| Iter.custom(items, Err(Unknown), |start| skip(start, k))
        \\
        \\skip : Iter(U64), U64 -> Try((U64, Iter(U64)), [NoMore])
        \\skip = |rest, k| match rest.next() {
        \\    One({ item, rest: after }) => {
        \\        if item > k { return Ok((item, after)) }
        \\        skip(after, k)
        \\    }
        \\    Skip({ rest: after }) => skip(after, k)
        \\    Done => Err(NoMore)
        \\}
        \\
        \\main : List(U64), U64 -> U64
        \\main = |list, k| from(list.iter().map(|x| x * 3), k).fold(0, |a, b| a * 3 + b)
        },
    };

    for (cases) |case| {
        const source = try std.mem.concat(allocator, u8, &.{ issue_13871_makers, case.source });
        defer allocator.free(source);
        var optimized = try lowerModuleWithOptions(allocator, source, .wrappers, .{ .tag_reachability = true });
        defer optimized.deinit(allocator);

        const per_element = try perElementProcSummary(allocator, &optimized.lowered, null);
        if (per_element.count != 0) {
            std.debug.print("{s}: {d} procedures called per item\n", .{ case.name, per_element.count });
            return error.TestUnexpectedResult;
        }
        expectLoweredIterChainAllocatesNothing(allocator, &optimized.lowered) catch |err| {
            std.debug.print("{s}: the loops allocate or call function values\n", .{case.name});
            return err;
        };
    }
}

test "issue 13871 dividing a call by its branching argument keeps the arguments' order" {
    // The branch moves in front of a call whose other arguments have effects.
    const source =
        \\seen : U64 -> U64
        \\seen = |x| {
        \\    dbg x
        \\    x
        \\}
        \\
        \\apply : U64, (U64 -> U64), U64 -> U64
        \\apply = |a, f, b| f(a) * 10 + f(b)
        \\
        \\run : U64 -> U64
        \\run = |k| apply(seen(k + 1), if seen(k) > 0 { |x| x * 2 } else { |x| x + 7 }, seen(k + 2))
        \\
        \\show : U64 -> U64
        \\show = |k| {
        \\    dbg run(k)
        \\    k
        \\}
        \\
        \\main : U64
        \\main = show(0) + show(1)
    ;
    const allocator = std.testing.allocator;

    var plain = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer plain.deinit(allocator);
    var divided = try lowerModuleWithOptions(allocator, source, .wrappers, .{});
    defer divided.deinit(allocator);
    try expectReachableProcShapeFieldEqual(allocator, &divided.lowered, "erased_call_count", 0);

    var plain_run = try runLoweredWithHostEvents(allocator, &plain.lowered);
    defer plain_run.deinit(allocator);
    var divided_run = try runLoweredWithHostEvents(allocator, &divided.lowered);
    defer divided_run.deinit(allocator);
    try std.testing.expectEqual(eval.RuntimeHostEnv.Termination.returned, divided_run.termination);
    try std.testing.expectEqual(@as(usize, 8), divided_run.events.len);
    try expectRecordedRunsEqual(plain_run, divided_run);
}

test "issue 13871 an inlined body that repeats and returns early runs its effects in order" {
    const source =
        \\seen : U64 -> U64
        \\seen = |x| {
        \\    dbg x
        \\    x
        \\}
        \\
        \\skip : (List(U64), U64, U64) -> Try((U64, (List(U64), U64, U64)), [NoMore])
        \\skip = |(list, i, previous)| {
        \\    item = list.get(i) ? |_| NoMore
        \\    var $tries = 0
        \\    while $tries < 2 {
        \\        if seen(item + $tries) == 12 { return Ok((seen(100), (list, i + 1, item))) }
        \\        $tries = $tries + 1
        \\    }
        \\    if item > previous { return Ok((item, (list, i + 1, item))) }
        \\    skip((list, i + 1, previous + 1))
        \\}
        \\
        \\run : List(U64) -> U64
        \\run = |list| Iter.custom((list, 0, 4), Err(Unknown), skip).fold(0, |a, b| a * 3 + seen(b))
        \\
        \\main : U64
        \\main = {
        \\    dbg run([5, 1, 11, 2, 12, 9, 40])
        \\    dbg run([])
        \\    0
        \\}
    ;
    const allocator = std.testing.allocator;

    var plain = try lowerModuleWithOptions(allocator, source, .none, .{});
    defer plain.deinit(allocator);
    var inlined = try lowerModuleWithOptions(allocator, source, .wrappers, .{});
    defer inlined.deinit(allocator);
    try expectReachableProcShapeFieldEqual(allocator, &inlined.lowered, "erased_call_count", 0);

    var plain_run = try runLoweredWithHostEvents(allocator, &plain.lowered);
    defer plain_run.deinit(allocator);
    var inlined_run = try runLoweredWithHostEvents(allocator, &inlined.lowered);
    defer inlined_run.deinit(allocator);
    try std.testing.expectEqual(eval.RuntimeHostEnv.Termination.returned, inlined_run.termination);
    try std.testing.expect(plain_run.events.len > 12);
    try expectRecordedRunsEqual(plain_run, inlined_run);
}

/// How many additions that check for overflow the program holds, reachable
/// from its root.
fn checkedAddCount(allocator: Allocator, lowered: *const lir.CheckedPipeline.LoweredProgram) TestError!usize {
    const store = &lowered.lir_result.store;
    var reachable = try procsReachableFrom(allocator, lowered, &.{try rootProc(lowered)});
    defer reachable.deinit(allocator);
    var count: usize = 0;
    for (reachable.items) |proc_id| {
        const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;
        var stmts = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, allocator);
        defer stmts.deinit();
        while (try stmts.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .assign_low_level and stmt.assign_low_level.op == .num_int_add_crash_on_overflow) count += 1;
        }
    }
    return count;
}

test "range proving: a counter tested for inequality with its limit cannot overflow only when it starts at or below the limit" {
    const allocator = std.testing.allocator;
    const cases = [_]struct { name: []const u8, source: []const u8, proved: bool }{
        .{ .name = "starts at zero", .proved = true, .source =
        \\main : U64 -> U64
        \\main = |limit| {
        \\    var $i = 0.U64
        \\    var $acc = 0.U64
        \\    while $i != limit {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        },
        // A start past the limit counts up to the largest number and then
        // overflows.
        .{ .name = "starts anywhere", .proved = false, .source =
        \\main : U64, U64 -> U64
        \\main = |start, limit| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i != limit {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        },
        // A step of two passes over an odd limit.
        .{ .name = "steps by two", .proved = false, .source =
        \\main : U64 -> U64
        \\main = |limit| {
        \\    var $i = 0.U64
        \\    var $acc = 0.U64
        \\    while $i != limit {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + 2
        \\    }
        \\    $acc
        \\}
        },
        // The limit moves, so being at or below the last one says nothing.
        .{ .name = "limit changes", .proved = false, .source =
        \\main : U64, U64 -> U64
        \\main = |limit, mask| {
        \\    var $i = 0.U64
        \\    var $limit = limit
        \\    while $i != $limit {
        \\        $limit = $limit.bitwise_and(mask)
        \\        $i = $i + 1
        \\    }
        \\    $i
        \\}
        },
    };
    for (cases) |case| {
        var lowered = try lowerModuleWithOptions(allocator, case.source, .wrappers, .{ .prove_ranges = true });
        defer lowered.deinit(allocator);
        const checked = try checkedAddCount(allocator, &lowered.lowered);
        if ((checked == 0) != case.proved) {
            std.debug.print("{s}: {d} additions check for overflow\n", .{ case.name, checked });
            return error.TestUnexpectedResult;
        }
    }
}
