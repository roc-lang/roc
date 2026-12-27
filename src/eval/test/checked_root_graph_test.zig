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
const Graph = graph_mod.Graph;
const Walker = graph_mod.Walker;
const FunctionTypeMemo = graph_mod.FunctionTypeMemo;
const rootHoldsFunction = graph_mod.rootHoldsFunction;

/// Every root `ordinal` reads: those its row and the shared rows it reaches
/// name, ascending, each once.
fn rootReads(allocator: Allocator, graph: *const Graph, ordinal: usize) Allocator.Error![]Read {
    const reached = try allocator.alloc(bool, graph.starts.len - 1);
    defer allocator.free(reached);
    @memset(reached, false);
    var pending = std.ArrayList(usize).empty;
    defer pending.deinit(allocator);
    try pending.append(allocator, ordinal);
    const found = try allocator.alloc(?Read, graph.root_count);
    defer allocator.free(found);
    @memset(found, null);
    while (pending.pop()) |node| for (graph.row(node)) |read| {
        if (read.node < graph.root_count) {
            const through_wrapper = read.through_wrapper or if (found[read.node]) |other| other.through_wrapper else false;
            found[read.node] = .{ .node = read.node, .through_wrapper = through_wrapper };
        } else if (!reached[read.node]) {
            reached[read.node] = true;
            try pending.append(allocator, read.node);
        }
    };
    var out = std.ArrayList(Read).empty;
    errdefer out.deinit(allocator);
    for (found) |read| if (read) |present| try out.append(allocator, present);
    return try out.toOwnedSlice(allocator);
}

fn expectRootReads(graph: *const Graph, ordinal: usize, expected: []const Read) (Allocator.Error || error{TestExpectedEqual})!void {
    const reads = try rootReads(std.testing.allocator, graph, ordinal);
    defer std.testing.allocator.free(reads);
    try std.testing.expectEqualSlices(Read, expected, reads);
}

/// The position in `roots` of the root evaluating the definition `name`.
fn rootNamed(modules: []const *const checked.CheckedModuleArtifact, roots: []const Root, name: []const u8) ?u32 {
    for (roots, 0..) |root, ordinal| {
        const module = modules[root.module];
        const source = module.compile_time_roots.root(root.root).source;
        if (source != .def) continue;
        const env = module.moduleEnvConst();
        const pattern = env.store.patternAs(env.store.getDef(source.def).pattern, .assign) orelse continue;
        if (std.mem.eql(u8, env.getIdent(pattern.ident), name)) return @intCast(ordinal);
    }
    return null;
}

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
    for (0..3) |ordinal| {
        try expectRootReads(&graph, ordinal, &.{.{ .node = @intCast(ordinal + 1), .through_wrapper = true }});
    }
    try expectRootReads(&graph, 3, &.{});

    // A graph of `answer` and `base` alone walks both wrappers between them.
    var subset = try graph_mod.build(allocator, &modules, &.{ roots[0], roots[3] });
    defer subset.deinit(allocator);
    try expectRootReads(&subset, 0, &.{.{ .node = 1, .through_wrapper = true }});
}

test "Boxy root graph shares cyclic rows across roots" {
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
    for (0..roots.len) |ordinal| try expectRootReads(&graph, ordinal, &.{});

    // The first two roots run one function, and the graph holds one row for
    // it and for each template it reaches, however many roots reach them.
    try std.testing.expect(graph.starts.len - 1 > roots.len);
    var repeated: [64]Root = undefined;
    for (&repeated, 0..) |*root, index| root.* = roots[index % 2];
    var one = try graph_mod.build(allocator, artifacts, repeated[0..2]);
    defer one.deinit(allocator);
    var many = try graph_mod.build(allocator, artifacts, &repeated);
    defer many.deinit(allocator);
    try std.testing.expectEqual(one.starts.len - 2, many.starts.len - repeated.len);
    try std.testing.expectEqual(one.reads.len - one.starts[2], many.reads.len - many.starts[repeated.len]);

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

const Edge = struct { reader: []const u8, read: []const u8 };

/// Require the graph of every root of a program to give each root the same
/// reads in whatever order the roots are listed, `expected` among them.
fn expectSharedReads(source: []const u8, imports: []const Inspected.ModuleSource, expected: []const Edge) (Inspected.Error || Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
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
    // Evidence can be shared between templates. Each row must decode it
    // independently, even when one walk visits both templates.
    var evidence_probe = try Walker.init(allocator, modules.items, roots.items);
    defer evidence_probe.deinit();
    var probed_evidence = false;
    evidence: for (modules.items, 0..) |module, module_index| {
        for (module.static_dispatch_plans.evidence_nodes.items(), 0..) |node, node_index| {
            if (node.target.kind != .procedure or evidence_probe.moduleOf(node.target.kind.procedure.template.artifact) == null) continue;
            const id: static_dispatch.EvidenceNodeId = @fromBackingInt(@intCast(node_index));
            evidence_probe.evidence_visit = 1;
            try evidence_probe.nodes.append(allocator, id);
            try evidence_probe.drainNodes(@intCast(module_index));
            try std.testing.expect(evidence_probe.pending.items.len > 0);
            var rows = try evidence_probe.pending.clone(allocator);
            defer rows.deinit(allocator);
            const reads = try allocator.dupe(Read, evidence_probe.reads.items);
            defer allocator.free(reads);
            evidence_probe.pending.clearRetainingCapacity();
            evidence_probe.reads.clearRetainingCapacity();
            evidence_probe.evidence_visit = 2;
            try evidence_probe.nodes.append(allocator, id);
            try evidence_probe.drainNodes(@intCast(module_index));
            try std.testing.expectEqualDeep(rows.items, evidence_probe.pending.items);
            try std.testing.expectEqualSlices(Read, reads, evidence_probe.reads.items);
            probed_evidence = true;
            break :evidence;
        }
    }
    try std.testing.expect(probed_evidence);
    var graph = try graph_mod.build(allocator, modules.items, roots.items);
    defer graph.deinit(allocator);
    // Listing the roots the other way round meets every shared row in
    // another order, and changes no root's reads.
    const reversed = try allocator.dupe(Root, roots.items);
    defer allocator.free(reversed);
    std.mem.reverse(Root, reversed);
    var mirrored = try graph_mod.build(allocator, modules.items, reversed);
    defer mirrored.deinit(allocator);
    try std.testing.expectEqual(graph.starts.len, mirrored.starts.len);
    try std.testing.expectEqual(graph.reads.len, mirrored.reads.len);
    for (0..roots.items.len) |ordinal| {
        const reads = try rootReads(allocator, &graph, ordinal);
        defer allocator.free(reads);
        for (reads) |read| try std.testing.expect(read.node != ordinal);
        const mirrored_reads = try rootReads(allocator, &mirrored, roots.items.len - 1 - ordinal);
        defer allocator.free(mirrored_reads);
        std.mem.reverse(Read, mirrored_reads);
        for (mirrored_reads) |*read| read.node = @intCast(roots.items.len - 1 - read.node);
        try std.testing.expectEqualSlices(Read, reads, mirrored_reads);
    }
    for (expected) |edge| {
        const reads = try rootReads(allocator, &graph, rootNamed(modules.items, roots.items, edge.reader) orelse return error.TestUnexpectedResult);
        defer allocator.free(reads);
        const node = rootNamed(modules.items, roots.items, edge.read) orelse return error.TestUnexpectedResult;
        for (reads) |read| {
            if (read.node == node) break;
        } else return error.TestUnexpectedResult;
    }
}

test "checked dependency rows preserve shared calls, evidence and literal conversions" {
    try expectSharedReads(
        \\module [first, second]
        \\base = 37.I64
        \\shared : I64 -> I64
        \\shared = |x| base + x
        \\left = |x| shared(x)
        \\right = |x| shared(x)
        \\first = left(1.I64)
        \\second = right(2.I64)
    , &.{}, &.{ .{ .reader = "first", .read = "base" }, .{ .reader = "second", .read = "base" } });
}

test "checked dependency rows terminate mutual recursion and preserve imported reads" {
    try expectSharedReads(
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
    }}, &.{ .{ .reader = "first", .read = "base" }, .{ .reader = "second", .read = "base" } });
}

test "checked dependency rows preserve function-valued constant reads" {
    try expectSharedReads(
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
    , &.{}, &.{ .{ .reader = "first", .read = "chosen" }, .{ .reader = "chosen", .read = "base" }, .{ .reader = "second", .read = "chosen" } });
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
    // Depth-first search for a cycle, over the roots' rows and the shared
    // rows: 0 unvisited, 1 on the stack, 2 done. A read of a root's value
    // orders its reader after the whole of that root's row.
    const states = try allocator.alloc(u8, graph.starts.len - 1);
    defer allocator.free(states);
    @memset(states, 0);
    const Frame = struct { node: u32, next: u32 };
    var stack = std.ArrayList(Frame).empty;
    defer stack.deinit(allocator);
    for (0..roots.items.len) |start| {
        if (states[start] != 0) continue;
        states[start] = 1;
        try stack.append(allocator, .{ .node = @intCast(start), .next = 0 });
        while (stack.items.len != 0) {
            const top = &stack.items[stack.items.len - 1];
            const reads = graph.row(top.node);
            if (top.next == reads.len) {
                states[top.node] = 2;
                _ = stack.pop();
                continue;
            }
            const node = reads[top.next].node;
            top.next += 1;
            // Only shared rows are on a cycle: one of recursive functions.
            if (states[node] == 1) {
                try std.testing.expect(node >= roots.items.len);
                var position = stack.items.len;
                while (stack.items[position - 1].node != node) : (position -= 1) {
                    try std.testing.expect(stack.items[position - 1].node >= roots.items.len);
                }
            }
            if (states[node] == 0) {
                states[node] = 1;
                try stack.append(allocator, .{ .node = node, .next = 0 });
            }
        }
    }
}

test "a root calling functions that read many roots adds one read to the graph" {
    const allocator = std.testing.allocator;
    const values = 30;
    var sizes: [2]usize = undefined;
    for ([_]usize{ 10, 40 }, &sizes) |callers, *size| {
        var source = std.ArrayList(u8).empty;
        defer source.deinit(allocator);
        try source.print(allocator, "module [c{d}]\n", .{callers - 1});
        for (0..values) |i| try source.print(allocator, "k{d} : U64\nk{d} = List.len([{d}.U64, 1])\n", .{ i, i, i });
        for (0..values) |i| try source.print(allocator, "f{d} : U64 -> U64\nf{d} = |n| if n == 0 k{d} else f{d}(n - 1)\n", .{ i, i, i, i + 1 });
        try source.print(allocator, "f{d} : U64 -> U64\nf{d} = |n| n\n", .{ values, values });
        for (0..callers) |i| try source.print(allocator, "c{d} : U64\nc{d} = f0({d})\n", .{ i, i, i });
        var parsed = try Inspected.parseProgram(allocator, .module, source.items, &.{}, .{ .io = std.testing.io, .roots = .published_only });
        defer parsed.deinit(allocator);
        try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
        const module = &parsed.checked_artifact;
        var roots = std.ArrayList(Root).empty;
        defer roots.deinit(allocator);
        for (module.root_requests.compile_time_schedule.items()) |request_order| {
            const request = module.root_requests.requests.items()[request_order];
            try roots.append(allocator, .{ .module = 0, .root = request.compile_time_root.get().?, .request = request });
        }
        const modules = [_]*const checked.CheckedModuleArtifact{ module, &parsed.import_artifacts[0] };
        var graph = try graph_mod.build(allocator, &modules, roots.items);
        defer graph.deinit(allocator);
        const last = try rootReads(allocator, &graph, rootNamed(&modules, roots.items, "c9") orelse return error.TestUnexpectedResult);
        defer allocator.free(last);
        try std.testing.expect(last.len >= values);
        size.* = graph.reads.len;
    }
    // Each caller's row names its wrapper's, and its wrapper's names `f0`'s.
    try std.testing.expect(sizes[1] - sizes[0] <= 30 * 4);
}
