//! Tests that compile-time evaluation orders a constant after everything the
//! functions it can call read, however many constants pass those functions
//! along, under both specialization strategies, and that what a function reads
//! is found once however many constants call it.

const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");

const Timing = eval.CompileTimeFinalization.Timing;

const TestError = compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    std.mem.Allocator.Error ||
    error{ TestExpectedEqual, TestUnexpectedResult };

/// A chain of constants ending in `d8`, 1023, which is ready long after any
/// constant that names none of them.
const late_value =
    \\module [v]
    \\
    \\step : U64 -> U64
    \\step = |n| if n > 1000 0 else n * 2 + 1
    \\
    \\d0 : U64
    \\d0 = step(1)
    \\d1 : U64
    \\d1 = step(d0)
    \\d2 : U64
    \\d2 = step(d1)
    \\d3 : U64
    \\d3 = step(d2)
    \\d4 : U64
    \\d4 = step(d3)
    \\d5 : U64
    \\d5 = step(d4)
    \\d6 : U64
    \\d6 = step(d5)
    \\d7 : U64
    \\d7 = step(d6)
    \\d8 : U64
    \\d8 = step(d7)
    \\
    \\add : U64 -> U64
    \\add = |x| x + d8
    \\
    \\
;

/// Require `v` in `rest`, after the constants of `late_value`, to be `expected`.
fn expectValue(rest: []const u8, expected: u64, strategy: base.SpecializationStrategy) TestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const source = try std.mem.concat(gpa, u8, &.{ late_value, rest });
    defer gpa.free(source);
    try tmp.dir.writeFile(io, .{ .sub_path = "Order.roc", .data = source });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Order.roc", gpa);
    defer gpa.free(path);

    var build = try compile_build.BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
    defer build.deinit();
    try build.build(path);
    const coord = build.coordinator.?;
    try std.testing.expect(!coord.hasUserErrors());
    const artifact = artifact: {
        var packages = coord.packages.iterator();
        while (packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*module| {
                if (std.mem.eql(u8, module.name, "Order")) break :artifact module.checkedArtifact().?;
            }
        }
        return error.TestUnexpectedResult;
    };
    const env = artifact.moduleEnvConst();
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.source != .def) continue;
        const pattern = env.store.patternAs(env.store.getDef(root.source.def).pattern, .assign) orelse continue;
        if (!std.mem.eql(u8, env.getIdent(pattern.ident), "v")) continue;
        const image = artifact.const_store.image(artifact.const_store.imageOf(root.payloadFor(strategy).const_node) orelse return error.TestUnexpectedResult);
        return try std.testing.expectEqual(expected, std.mem.readInt(u64, image.bytes[0..8], .little));
    }
    return error.TestUnexpectedResult;
}

const Ordering = struct { name: []const u8, source: []const u8, expected: u64 };

const orderings = [_]Ordering{
    .{ .name = "passed along by two constants", .expected = 1024, .source =
    \\h0 : { a : U64 -> U64 }
    \\h0 = { a: add }
    \\
    \\h1 : { a : U64 -> U64 }
    \\h1 = { a: h0.a }
    \\
    \\h2 : { a : U64 -> U64 }
    \\h2 = { a: h1.a }
    \\
    \\v : U64
    \\v = (h2.a)(1)
    },
    .{ .name = "chosen while evaluating", .expected = 1024, .source =
    \\pick : U64 -> (U64 -> U64)
    \\pick = |k| if k == 7 |x| x + d8 else |x| x * 2
    \\
    \\h0 : { a : U64 -> U64 }
    \\h0 = { a: pick(d1) }
    \\
    \\h1 : { a : U64 -> U64 }
    \\h1 = { a: h0.a }
    \\
    \\h2 : { a : U64 -> U64 }
    \\h2 = { a: h1.a }
    \\
    \\v : U64
    \\v = (h2.a)(1)
    },
    .{ .name = "returned by a function", .expected = 1024, .source =
    \\box : { a : U64 -> U64 }
    \\box = { a: add }
    \\
    \\get : U64 -> { a : U64 -> U64 }
    \\get = |_| box
    \\
    \\box2 : { a : U64 -> U64 }
    \\box2 = get(0)
    \\
    \\run : { a : U64 -> U64 } -> U64
    \\run = |b| (b.a)(1)
    \\
    \\v : U64
    \\v = run(box2)
    },
    .{ .name = "held in a tag", .expected = 1024, .source =
    \\T : [F(U64 -> U64), N]
    \\
    \\t0 : T
    \\t0 = F(|x| x + d8)
    \\
    \\t1 : T
    \\t1 = match t0 {
    \\    F(g) => F(g)
    \\    N => N
    \\}
    \\
    \\t2 : T
    \\t2 = t1
    \\
    \\v : U64
    \\v = match t2 {
    \\    F(g) => g(1)
    \\    N => 0
    \\}
    },
    .{ .name = "wrapped by other functions", .expected = 1026, .source =
    \\make : (U64 -> U64) -> (U64 -> U64)
    \\make = |g| |x| g(x) + 1
    \\
    \\m0 : U64 -> U64
    \\m0 = make(add)
    \\
    \\m1 : U64 -> U64
    \\m1 = make(m0)
    \\
    \\v : U64
    \\v = m1(1)
    },
    .{ .name = "wrapped in a list", .expected = 2054, .source =
    \\fs : List(U64 -> U64)
    \\fs = [add, |x| x * 2]
    \\
    \\gs : List(U64 -> U64)
    \\gs = fs.map(|g| |x| g(x) + 1)
    \\
    \\hs : List(U64 -> U64)
    \\hs = gs.map(|g| |x| g(x) + 1)
    \\
    \\v : U64
    \\v = hs.fold(1, |acc, g| g(acc))
    },
};

fn expectOrderings(strategy: base.SpecializationStrategy) TestError!void {
    for (orderings) |ordering| {
        errdefer std.debug.print("a function {s}, under {t}\n", .{ ordering.name, strategy });
        try expectValue(ordering.source, ordering.expected, strategy);
    }
}

test "issue 15089: a constant waits for what a function other constants pass along reads (lss)" {
    try expectOrderings(.lss);
}

test "issue 15089: a constant waits for what a function other constants pass along reads (boxy)" {
    try expectOrderings(.boxy);
}

/// The work counts of evaluating a module whose `callers` constants each call
/// the first of a chain of functions reading `values` constants between them.
fn evaluationOfCallers(callers: usize, values: usize, strategy: base.SpecializationStrategy) TestError!eval.CompileTimeFinalization.TimingSnapshot {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa, "module [c0]\n");
    for (0..values) |i| try source.print(gpa, "k{d} : U64\nk{d} = List.len([{d}.U64, 1])\n", .{ i, i, i });
    for (0..values) |i| try source.print(gpa, "f{d} : U64 -> U64\nf{d} = |n| if n == 0 k{d} else f{d}(n - 1)\n", .{ i, i, i, i + 1 });
    try source.print(gpa, "f{d} : U64 -> U64\nf{d} = |n| n\n", .{ values, values });
    for (0..callers) |i| try source.print(gpa, "c{d} : U64\nc{d} = f0({d})\n", .{ i, i, i });
    try tmp.dir.writeFile(io, .{ .sub_path = "Callers.roc", .data = source.items });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Callers.roc", gpa);
    defer gpa.free(path);

    var build = try compile_build.BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
    defer build.deinit();
    build.setDetailedLoweringTiming(true);
    try build.build(path);
    const coord = build.coordinator.?;
    try std.testing.expect(!coord.hasUserErrors());
    var total = Timing.init(io);
    total.addSnapshot(coord.ctfe_timing.snapshot());
    total.addSnapshot(coord.module_ctfe_timing.snapshot());
    const counts = total.snapshot();
    // Every constant is evaluated, in an order the graph gives.
    try std.testing.expect(counts.roots_evaluated >= callers + values);
    try std.testing.expect(countOf(counts, .root_graph_reads) >= callers + values);
    return counts;
}

fn countOf(counts: eval.CompileTimeFinalization.TimingSnapshot, count: Timing.Count) u64 {
    return counts.counts[@backingInt(count)];
}

fn expectCallersShareReads(strategy: base.SpecializationStrategy) TestError!void {
    const few = countOf(try evaluationOfCallers(10, 60, strategy), .root_graph_reads);
    const many = countOf(try evaluationOfCallers(50, 60, strategy), .root_graph_reads);
    try std.testing.expect(many > few);
    try std.testing.expect(many - few <= 40 * 6);
}

test "issue 15089: a constant calling functions that read many constants adds a few reads (lss)" {
    try expectCallersShareReads(.lss);
}

test "issue 15089: a constant calling functions that read many constants adds a few reads (boxy)" {
    try expectCallersShareReads(.boxy);
}

test "issue 15089: the thread naming slow constants does not look at them once for each constant" {
    const counts = try evaluationOfCallers(400, 1, .lss);
    // It looks when it starts, once a slow constant can be due, and at the end.
    const threshold_ns = 3 * std.time.ns_per_s;
    try std.testing.expect(countOf(counts, .progress_looks) <= 2 + 2 * (counts.total_ns / threshold_ns + 1));
}
