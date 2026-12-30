//! Checked root graph tests over checked programs built from Roc source.
//! Building a checked program runs the whole front end, so these tests live
//! in `compiler_suites_test`, which links the whole compiler, rather than in
//! the `eval` module's own tests.

const std = @import("std");
const base = @import("base");
const check = @import("check");
const eval = @import("eval");

const Allocator = std.mem.Allocator;
const checked = check.CheckedArtifact;
const static_dispatch = check.StaticDispatchRegistry;
const Inspected = eval.Inspected;
const graph_mod = eval.checked_root_graph;
const Root = graph_mod.Root;
const Read = graph_mod.Read;
const TemplateKey = graph_mod.TemplateKey;
const Walker = graph_mod.Walker;
const FunctionTypeMemo = graph_mod.FunctionTypeMemo;
const rootHoldsFunction = graph_mod.rootHoldsFunction;

test "checked root graph shares a pending initializer and reaches through an omitted function value" {
    const allocator = std.testing.allocator;
    var parsed = try Inspected.parseProgram(allocator, .module,
        \\module [answer]
        \\base : I64
        \\base = 5 + 2
        \\offset : I64
        \\offset = base * 2
        \\calls : List(I64 -> I64)
        \\calls = [|n| n + offset]
        \\answer : I64
        \\answer = calls.fold(1, |acc, f| f(acc))
    , &.{}, .{ .io = std.testing.io, .roots = .published_only, .evaluation_phase = .post_frontend });
    defer parsed.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
    const module = &parsed.checked_artifact;
    var roots: [4]Root = undefined;
    for ([_][]const u8{ "answer", "calls", "offset", "base" }, &roots) |name, *root| {
        const def = parsed.can.explicitRootDefByName(name).?;
        root.* = for (module.root_requests.compile_time_schedule.items()) |order| {
            const req = module.root_requests.requests.items()[order];
            if (req.source == .def and req.source.def == def)
                break .{ .module = 0, .root = req.compile_time_root.get().?, .request = req };
        } else return error.TestExpectedEqual;
    }
    const modules = [_]*const checked.CheckedModuleArtifact{ module, &parsed.import_artifacts[0] };
    var graph = try graph_mod.build(allocator, &modules, &roots);
    defer graph.deinit(allocator);
    for (graph.deps[0..3], 1..) |reads, producer| {
        try std.testing.expectEqualSlices(graph_mod.Read, &.{.{ .producer = @intCast(producer), .through_wrapper = true }}, reads);
    }
    try std.testing.expectEqual(@as(usize, 0), graph.deps[3].len);

    // Both when building a smaller graph and when projecting a stage of
    // the existing graph, `answer` still reads `base` behind BOTH wrappers.
    var subset = try graph_mod.build(allocator, &modules, &.{ roots[0], roots[3] });
    defer subset.deinit(allocator);
    try std.testing.expectEqualSlices(graph_mod.Read, &.{.{ .producer = 1, .through_wrapper = true }}, subset.deps[0]);
    var projection: graph_mod.Projection = .{};
    defer projection.deinit(allocator);
    projection.start(&graph, 0);
    var found = false;
    while (projection.next()) |read| {
        if (read.producer == 3) found = true else try projection.omit(allocator, &graph, read);
    }
    try std.testing.expect(found);
}

test "projected reads cross excluded wrapper cycles but not slot-only reads" {
    // Root 0 reaches 3 through the omitted cycle 1 <-> 2. It reads 4's
    // value, not its initializer, so it must not acquire a read of 5.
    const graph: graph_mod.Graph = .{ .deps = &.{
        &.{ Read{ .producer = 1, .through_wrapper = true }, Read{ .producer = 4 } },
        &.{Read{ .producer = 2, .through_wrapper = true }},
        &.{ Read{ .producer = 0 }, Read{ .producer = 1, .through_wrapper = true }, Read{ .producer = 3 } },
        &.{},
        &.{Read{ .producer = 5 }},
        &.{},
    } };
    var projection: graph_mod.Projection = .{};
    defer projection.deinit(std.testing.allocator);
    for ([_]bool{ false, true, false }) |include_middle| {
        projection.start(&graph, 0);
        var seen: [6]bool = @splat(false);
        while (projection.next()) |read| {
            if (read.producer == 3 or read.producer == 5 or (include_middle and read.producer == 2)) {
                seen[read.producer] = true;
            } else try projection.omit(std.testing.allocator, &graph, read);
        }
        try std.testing.expectEqual([6]bool{ false, false, include_middle, !include_middle, false, false }, seen);
    }
}

test "Boxy root graph shares cyclic summaries across roots" {
    const allocator = std.testing.allocator;
    var parsed = try Inspected.parseProgram(allocator, .module,
        \\module [first, second, third]
        \\import Helpers
        \\first = Helpers.read(2.I64)
        \\second = Helpers.read(3.I64)
        \\third = Helpers.clean(4.I64)
    , &.{
        .{ .name = "Helpers", .source =
        \\module [read, clean]
        \\make = |n| |x| x + n
        \\stored = make(9.I64)
        \\read : I64 -> I64
        \\read = |n| if n == 0 stored(0.I64) else again(n - 1)
        \\again : I64 -> I64
        \\again = |n| read(n)
        \\clean : I64 -> I64
        \\clean = |n| n + 1
        },
        .{ .name = "Unused", .source =
        \\module [unused]
        \\unused = |x| x
        },
    }, .{ .io = std.testing.io, .roots = .published_only });
    defer parsed.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
    const consumer = &parsed.checked_artifact;
    const views = try allocator.alloc(checked.ImportedModuleView, parsed.import_artifacts.len + 1);
    defer allocator.free(views);
    views[0] = checked.importedView(consumer);
    for (parsed.import_artifacts, views[1..]) |*artifact, *view| view.* = checked.importedView(artifact);
    try std.testing.expectEqual(@as(usize, 3), consumer.root_requests.compile_time_schedule.items().len);
    var roots: [3]Root = undefined;
    for (&roots, consumer.root_requests.compile_time_schedule.items()) |*root, order| {
        const request = consumer.root_requests.requests.items()[order];
        root.* = .{ .module = 0, .root = request.compile_time_root.get().?, .request = request };
    }
    const artifacts = try allocator.alloc(*const checked.CheckedModuleArtifact, views.len);
    defer allocator.free(artifacts);
    artifacts[0] = consumer;
    for (parsed.import_artifacts, artifacts[1..]) |*artifact, *out| out.* = artifact;
    var graph = try graph_mod.build(allocator, artifacts, &roots);
    defer graph.deinit(allocator);
    // The imported values are visible, not roots this batch owns or schedules.
    for (graph.deps) |deps| try std.testing.expectEqual(@as(usize, 0), deps.len);

    // Construct cold summaries in both orders, not only replay them backwards.
    for ([_]bool{ false, true }) |reverse| {
        var walker = try Walker.initViews(allocator, views, &roots);
        defer walker.deinit();
        for (0..roots.len) |position| {
            const ordinal = if (reverse) roots.len - 1 - position else position;
            const deps = try walker.dependencies(roots[ordinal], @intCast(ordinal));
            defer allocator.free(deps);
            try std.testing.expectEqualSlices(Read, graph.deps[ordinal], deps);
        }
        const decoded = walker.summaries.count();
        const edges = walker.summary_templates.items.len;
        try std.testing.expect(decoded > 0);
        for (0..32) |round| {
            for (0..roots.len) |position| {
                const ordinal = if (round % 2 == 0) position else roots.len - 1 - position;
                const deps = try walker.dependencies(roots[ordinal], @intCast(ordinal));
                defer allocator.free(deps);
                try std.testing.expectEqualSlices(Read, graph.deps[ordinal], deps);
            }
        }
        try std.testing.expectEqual(decoded, walker.summaries.count());
        try std.testing.expectEqual(edges, walker.summary_templates.items.len);
        // Unused is visible but its template bodies are never decoded.
        for (walker.visited[views.len - 1]) |stamp| try std.testing.expectEqual(@as(u32, 0), stamp);
    }

    const FailureCase = struct {
        fn run(a: Allocator, modules: []const *const checked.CheckedModuleArtifact, requested: []const Root) Allocator.Error!void {
            var candidate = try graph_mod.build(a, modules, requested);
            defer candidate.deinit(a);
        }
    };
    try std.testing.checkAllAllocationFailures(allocator, FailureCase.run, .{ @as([]const *const checked.CheckedModuleArtifact, artifacts), @as([]const Root, &roots) });
}

test "CTFE root classification resolves nominal backings throughout the checked program" {
    const allocator = std.testing.allocator;
    for ([_]struct { source: []const u8, holds_function: bool }{
        .{ .source =
        \\Holder := { value : I64 }.{
        \\    make : I64 -> Holder
        \\    make = |n| { value: n }
        \\}
        , .holds_function = false },
        .{ .source =
        \\Holder := { call : I64 -> I64 }.{
        \\    make : I64 -> Holder
        \\    make = |n| { call: |x| x + n }
        \\}
        , .holds_function = true },
    }) |case| {
        var parsed = try Inspected.parseProgram(allocator, .module,
            \\module [value]
            \\import Holder
            \\value : Holder
            \\value = Holder.make(7)
        , &.{.{ .name = "Holder", .source = case.source }}, .{ .io = std.testing.io, .roots = .published_only });
        defer parsed.deinit(allocator);
        try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
        const consumer = &parsed.checked_artifact;
        // The import artifacts list the builtin module, then the program's
        // imports in order; `Holder` is the program's only import.
        try std.testing.expectEqual(@as(usize, 2), parsed.import_artifacts.len);
        const holder = &parsed.import_artifacts[1];
        try std.testing.expectEqual(@as(usize, 1), consumer.root_requests.compile_time_schedule.items().len);
        const request = consumer.root_requests.compileTimeRequests().at(0);
        // A nominal can be supplied by the ownership anchor, a platform
        // relation, or an ordinary import. None needs a pending CTFE root.
        const root: Root = .{ .module = 0, .root = request.compile_time_root.get().?, .request = request };
        // Each program configuration gets its own memo, so each call walks.
        var memos: [3]FunctionTypeMemo = .{ .{}, .{}, .{} };
        defer for (&memos) |*memo| memo.deinit(allocator);
        try std.testing.expectEqual(case.holds_function, try rootHoldsFunction(allocator, &memos[0], &.{consumer}, .{ .root = checked.loweringView(holder), .imports = &.{checked.importedView(consumer)} }, root));
        try std.testing.expectEqual(case.holds_function, try rootHoldsFunction(allocator, &memos[1], &.{consumer}, .{ .root = checked.loweringViewWithRelations(consumer, &.{checked.importedView(holder)}) }, root));
        try std.testing.expectEqual(case.holds_function, try rootHoldsFunction(allocator, &memos[2], &.{consumer}, .{ .root = checked.loweringView(consumer), .imports = &.{checked.importedView(holder)} }, root));
    }
}

test "a publication's strategy alone decides which evaluator stores a function-holding root" {
    const allocator = std.testing.allocator;
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var parsed = try Inspected.parseProgram(allocator, .module,
            \\module [table, plain, total]
            \\add_one : I64 -> I64
            \\add_one = |x| x + 1
            \\table : List(I64 -> I64)
            \\table = [add_one, |x| x * 2]
            \\plain : I64
            \\plain = 40 + 2
            \\total : I64
            \\total = table.fold(plain, |acc, f| f(acc))
        , &.{}, .{ .io = std.testing.io, .roots = .published_only, .strategy = strategy });
        defer parsed.deinit(allocator);
        try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
        const module = &parsed.checked_artifact;
        const views = try allocator.alloc(checked.ImportedModuleView, parsed.import_artifacts.len);
        defer allocator.free(views);
        for (parsed.import_artifacts, views) |*artifact, *view| view.* = checked.importedView(artifact);
        const other: base.SpecializationStrategy = switch (strategy) {
            .lss => .boxy,
            .boxy => .lss,
        };
        var constants: usize = 0;
        var holding: usize = 0;
        var memo: FunctionTypeMemo = .{};
        defer memo.deinit(allocator);
        for (module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = module.root_requests.requests.items()[request_order];
            const root_id = request.compile_time_root.get().?;
            const root = module.compile_time_roots.root(root_id);
            if (root.kind != .constant) continue;
            constants += 1;
            const holds = try rootHoldsFunction(allocator, &memo, &.{module}, .{ .root = checked.loweringView(module), .imports = views }, .{ .module = 0, .root = root_id, .request = request });
            if (holds) holding += 1;
            // The publication's strategy has every value.
            try std.testing.expect(!root.needsEvaluation(strategy));
            // A value holding no function is the same value under either
            // strategy, whichever evaluator stored it, a reader of the
            // function-holding root's among them. A function value exists
            // only in the representation of the evaluator that stored it.
            try std.testing.expectEqual(holds, root.needsEvaluation(other));
            try std.testing.expectEqual(holds and strategy == .boxy, root.boxy_value != null);
            try std.testing.expectEqual(holds and strategy == .boxy, root.payload == .unevaluated);
        }
        try std.testing.expectEqual(@as(usize, 3), constants);
        try std.testing.expectEqual(@as(usize, 1), holding);
    }
}

fn expectSharedDependencies(source: []const u8, imports: []const Inspected.ModuleSource) (Inspected.Error || Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const allocator = std.testing.allocator;
    var parsed = try Inspected.parseProgram(allocator, .module, source, imports, .{ .io = std.testing.io, .roots = .published_only });
    defer parsed.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
    var modules = std.ArrayList(*checked.CheckedModuleArtifact).empty;
    defer modules.deinit(allocator);
    try modules.append(allocator, &parsed.checked_artifact);
    for (parsed.import_artifacts) |*artifact| try modules.append(allocator, artifact);
    var roots = std.ArrayList(Root).empty;
    defer roots.deinit(allocator);
    for (modules.items, 0..) |module, index| {
        for (module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = module.root_requests.requests.items()[request_order];
            try roots.append(allocator, .{ .module = @intCast(index), .root = request.compile_time_root.get().?, .request = request });
        }
    }
    try std.testing.expect(roots.items.len >= 3);
    // Evidence can be shared between templates. Each summary must decode
    // it independently even when both templates belong to one root walk.
    var evidence_probe = try Walker.init(allocator, modules.items, roots.items);
    defer evidence_probe.deinit();
    evidence_probe.visit = 1;
    var probed_evidence = false;
    evidence: for (modules.items, 0..) |module, module_index| {
        for (module.static_dispatch_plans.evidence_nodes.items(), 0..) |node, node_index| {
            if (node.target.kind != .procedure or evidence_probe.moduleOf(node.target.kind.procedure.template.artifact) == null) continue;
            const id: static_dispatch.EvidenceNodeId = @fromBackingInt(@intCast(node_index));
            evidence_probe.evidence_visit = 1;
            try evidence_probe.nodes.append(allocator, id);
            try evidence_probe.drainNodes(@intCast(module_index));
            try std.testing.expect(evidence_probe.pending.items.len > 0);
            const targets = try allocator.dupe(TemplateKey, evidence_probe.pending.items);
            defer allocator.free(targets);
            const reads = try allocator.dupe(Read, evidence_probe.reads.items);
            defer allocator.free(reads);
            evidence_probe.pending.clearRetainingCapacity();
            evidence_probe.reads.clearRetainingCapacity();
            evidence_probe.evidence_visit = 2;
            try evidence_probe.nodes.append(allocator, id);
            try evidence_probe.drainNodes(@intCast(module_index));
            try std.testing.expectEqualSlices(TemplateKey, targets, evidence_probe.pending.items);
            try std.testing.expectEqualSlices(Read, reads, evidence_probe.reads.items);
            probed_evidence = true;
            break :evidence;
        }
    }
    try std.testing.expect(probed_evidence);
    var shared = try Walker.init(allocator, modules.items, roots.items);
    defer shared.deinit();
    var expected = std.ArrayList([]const Read).empty;
    defer {
        for (expected.items) |deps| allocator.free(deps);
        expected.deinit(allocator);
    }
    var total_reads: usize = 0;
    for (roots.items, 0..) |root, ordinal| {
        var isolated = try Walker.init(allocator, modules.items, roots.items);
        defer isolated.deinit();
        const deps = try isolated.dependencies(root, @intCast(ordinal));
        expected.append(allocator, deps) catch |err| {
            allocator.free(deps);
            return err;
        };
        total_reads += deps.len;
        const actual = try shared.dependencies(root, @intCast(ordinal));
        defer allocator.free(actual);
        try std.testing.expectEqualSlices(Read, deps, actual);
        for (actual) |dependency| try std.testing.expect(dependency.producer != ordinal);
    }
    try std.testing.expect(total_reads > 0);
    const decoded = shared.summaries.count();
    const templates_len = shared.summary_templates.items.len;
    const reads_len = shared.summary_reads.items.len;
    try std.testing.expect(decoded > 0);
    // A second traversal in reverse root order must reuse complete summaries,
    // including evidence that another template happened to visit first.
    var ordinal = roots.items.len;
    while (ordinal > 0) {
        ordinal -= 1;
        const actual = try shared.dependencies(roots.items[ordinal], @intCast(ordinal));
        defer allocator.free(actual);
        try std.testing.expectEqualSlices(Read, expected.items[ordinal], actual);
    }
    try std.testing.expectEqual(decoded, shared.summaries.count());
    try std.testing.expectEqual(templates_len, shared.summary_templates.items.len);
    try std.testing.expectEqual(reads_len, shared.summary_reads.items.len);
}

test "checked dependency summaries preserve shared calls, evidence and literal conversions" {
    try expectSharedDependencies(
        \\module [first, second]
        \\base = 37.I64
        \\shared : I64 -> I64
        \\shared = |x| base + x
        \\left = |x| shared(x)
        \\right = |x| shared(x)
        \\first = left(1.I64)
        \\second = right(2.I64)
    , &.{});
}

test "checked dependency summaries terminate mutual recursion and preserve imported reads" {
    try expectSharedDependencies(
        \\module [first, second]
        \\import Helpers
        \\first = Helpers.down(3.I64)
        \\second = Helpers.down(4.I64)
    , &.{.{ .name = "Helpers", .source =
        \\module [down]
        \\base = 37.I64
        \\down : I64 -> I64
        \\down = |n| if n == 0 base else bounce(n - 1)
        \\bounce : I64 -> I64
        \\bounce = |n| down(n)
    }});
}

test "checked dependency summaries preserve function-valued constant reads" {
    try expectSharedDependencies(
        \\module [first, second]
        \\base = 37.I64
        \\add : I64 -> I64
        \\add = |n| base + n
        \\sub : I64 -> I64
        \\sub = |n| base - n
        \\choose : Bool -> (I64 -> I64)
        \\choose = |pick_add| if pick_add add else sub
        \\chosen = choose(Bool.True)
        \\first = chosen(1.I64)
        \\second = chosen(2.I64)
    , &.{});
}

test "polymorphic constant instances read no instance that reads them back" {
    const allocator = std.testing.allocator;
    // `program`'s canonical instance requires a `description` instance of
    // its own type, and its body reads `store` at `store`'s canonical type,
    // whose instance reads a `description` instance in turn.
    var parsed = try Inspected.parseProgram(allocator, .module,
        \\module [program]
        \\description = Hidden
        \\store = { d: description }
        \\program = {
        \\    a: [store.d, Shown],
        \\    b: match store.d {
        \\        Hidden => "hidden"
        \\    },
        \\}
    , &.{}, .{ .io = std.testing.io, .roots = .published_only });
    defer parsed.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
    var modules = std.ArrayList(*const checked.CheckedModuleArtifact).empty;
    defer modules.deinit(allocator);
    try modules.append(allocator, &parsed.checked_artifact);
    for (parsed.import_artifacts) |*artifact| try modules.append(allocator, artifact);
    var roots = std.ArrayList(Root).empty;
    defer roots.deinit(allocator);
    var instances: usize = 0;
    for (modules.items, 0..) |module, index| {
        var requests = module.root_requests.compileTimeRequests().iterator();
        while (requests.next()) |request| {
            const root = request.compile_time_root.get().?;
            if (module.compile_time_roots.root(root).literal_argument) |argument| {
                if (argument.site.kind == .constant_instance) instances += 1;
            }
            try roots.append(allocator, .{ .module = @intCast(index), .root = root, .request = request });
        }
    }
    // The canonical instance of each constant, and the instances other
    // frames require.
    try std.testing.expect(instances > 3);
    var graph = try graph_mod.build(allocator, modules.items, roots.items);
    defer graph.deinit(allocator);
    // Depth-first search for a cycle: 0 unvisited, 1 on the stack, 2 done.
    const states = try allocator.alloc(u8, roots.items.len);
    defer allocator.free(states);
    @memset(states, 0);
    const Frame = struct { root: u32, next: u32 };
    var stack = std.ArrayList(Frame).empty;
    defer stack.deinit(allocator);
    for (0..roots.items.len) |start| {
        if (states[start] != 0) continue;
        states[start] = 1;
        try stack.append(allocator, .{ .root = @intCast(start), .next = 0 });
        while (stack.items.len != 0) {
            const top = &stack.items[stack.items.len - 1];
            const deps = graph.deps[top.root];
            if (top.next == deps.len) {
                states[top.root] = 2;
                _ = stack.pop();
                continue;
            }
            const producer = deps[top.next].producer;
            top.next += 1;
            try std.testing.expect(states[producer] != 1);
            if (states[producer] == 0) {
                states[producer] = 1;
                try stack.append(allocator, .{ .root = producer, .next = 0 });
            }
        }
    }
}

test "a constant reads what the procedure aliases it calls through read" {
    const allocator = std.testing.allocator;
    var parsed = try Inspected.parseProgram(allocator, .module,
        \\module [by_name, by_name_generic, by_name_literal, by_dispatch, by_dispatch_generic, by_dispatch_literal, by_dispatch_chain]
        \\base : U64
        \\base = List.len([1.U8, 2, 3]) * 2
        \\Odd := [O(U64)].{
        \\    from_numeral : Numeral -> Try(Odd, [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(O(base * 2))
        \\}
        \\add : U64 -> U64
        \\add = |n| n + base
        \\add_alias = add
        \\second : a, U64 -> U64
        \\second = |_, n| n + base
        \\second_alias = second
        \\literal : {} -> n where [n.from_numeral : Numeral -> Try(n, [InvalidNumeral(Str)])]
        \\literal = |{}| 77
        \\odd_by_name : {} -> Odd
        \\odd_by_name = literal
        \\Cell := [C(U64)].{
        \\    get : Cell -> U64
        \\    get = get_with
        \\    get_with : Cell -> U64
        \\    get_with = |C(n)| n + base
        \\    pick : Cell, a -> U64
        \\    pick = pick_with
        \\    pick_with : Cell, a -> U64
        \\    pick_with = |C(n), _| n + base
        \\    odd : Cell -> Odd
        \\    odd = odd_with
        \\    odd_with : Cell -> n where [n.from_numeral : Numeral -> Try(n, [InvalidNumeral(Str)])]
        \\    odd_with = |_| 77
        \\    chain : Cell -> Odd
        \\    chain = chain_middle
        \\    chain_middle = odd_with
        \\}
        \\by_name : U64
        \\by_name = add_alias(1)
        \\by_name_generic : U64
        \\by_name_generic = second_alias("a", 1)
        \\by_name_literal : Odd
        \\by_name_literal = odd_by_name({})
        \\by_dispatch : U64
        \\by_dispatch = Cell.C(1).get()
        \\by_dispatch_generic : U64
        \\by_dispatch_generic = Cell.C(1).pick("a")
        \\by_dispatch_literal : Odd
        \\by_dispatch_literal = Cell.C(1).odd()
        \\by_dispatch_chain : Odd
        \\by_dispatch_chain = Cell.C(1).chain()
    , &.{}, .{ .io = std.testing.io, .roots = .published_only, .evaluation_phase = .post_frontend });
    defer parsed.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
    const module = &parsed.checked_artifact;
    // The roots an evaluation completes, as finalization lists them.
    var roots = std.ArrayList(Root).empty;
    defer roots.deinit(allocator);
    for (module.root_requests.compile_time_schedule.items()) |order| {
        const request = module.root_requests.requests.items()[order];
        const root = request.compile_time_root.get().?;
        if (!module.compile_time_roots.root(root).needsEvaluation(.boxy)) continue;
        try roots.append(allocator, .{ .module = 0, .root = root, .request = request });
    }
    const rootNamed = struct {
        fn get(program: *const eval.Inspected.ParsedResources, listed: []const Root, name: []const u8) error{TestExpectedEqual}!u32 {
            const def = program.can.explicitRootDefByName(name) orelse return error.TestExpectedEqual;
            for (listed, 0..) |root, ordinal| if (root.request.source == .def and root.request.source.def == def) return @intCast(ordinal);
            return error.TestExpectedEqual;
        }
    }.get;
    const modules = [_]*const checked.CheckedModuleArtifact{ module, &parsed.import_artifacts[0] };
    var graph = try graph_mod.build(allocator, &modules, roots.items);
    defer graph.deinit(allocator);
    const base_root = try rootNamed(&parsed, roots.items, "base");
    // Each constant is ordered after `base`, which its evaluation reads.
    for ([_][]const u8{ "by_name", "by_name_generic", "by_name_literal", "by_dispatch", "by_dispatch_generic", "by_dispatch_literal", "by_dispatch_chain" }) |name| {
        const reached = try allocator.alloc(bool, roots.items.len);
        defer allocator.free(reached);
        @memset(reached, false);
        var work = std.ArrayList(u32).empty;
        defer work.deinit(allocator);
        try work.append(allocator, try rootNamed(&parsed, roots.items, name));
        while (work.pop()) |ordinal| for (graph.deps[ordinal]) |read| {
            if (reached[read.producer]) continue;
            reached[read.producer] = true;
            try work.append(allocator, read.producer);
        };
        if (!reached[base_root]) {
            std.log.err("constant '{s}' is not ordered after the constant it reads", .{name});
            return error.TestUnexpectedResult;
        }
    }
}
