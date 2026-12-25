//! The uses of a type share its ground parts (design.md "Shared Ground
//! Types"), and no shared part has a cycle. A definition whose inferred type
//! holds itself, and an alias that names itself, are errors in the module that
//! declares them, so its finished types have no cycle and another module's uses
//! add no error of their own. A use in the declaring module reads the type
//! before it is finished, and reports the cycle again when its own type holds
//! it. Each program is checked twice against one cache directory, so the second
//! check reads the finished types from the cache.

const std = @import("std");
const reporting = @import("reporting");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const CacheManager = @import("../cache_manager.zig").CacheManager;

const BuildEnv = compile_build.BuildEnv;
const Allocator = std.mem.Allocator;

const TestError = Allocator.Error || compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError || std.Io.Dir.CreateDirPathError ||
    std.Io.Writer.Error || error{ TestExpectedEqual, TestUnexpectedResult };

const Source = struct { name: []const u8, text: []const u8 };

/// Check `sources`, whose root is `App.roc`, with an empty cache and then with
/// the cache that left. Both checks must report the same text, and
/// `expected` lists the file and title of each report in it.
fn expectReports(sources: []const Source, expected: []const u8) TestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    for (sources) |source| try tmp.dir.writeFile(io, .{ .sub_path = source.name, .data = source.text });
    try tmp.dir.createDirPath(io, "cache");
    const root = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(root);
    const app_path = try tmp.dir.realPathFileAlloc(io, "App.roc", gpa);
    defer gpa.free(app_path);
    const cache_path = try tmp.dir.realPathFileAlloc(io, "cache", gpa);
    defer gpa.free(cache_path);

    var cold_text: ?[]u8 = null;
    defer if (cold_text) |text| gpa.free(text);
    for ([_]enum { cold, warm }{ .cold, .warm }) |run| {
        var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), root, io, .lss);
        defer build_env.deinit();
        const manager = try gpa.create(CacheManager);
        manager.* = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = cache_path, .roc_ctx = build_env.filesystem }, build_env.filesystem);
        build_env.setCacheManager(manager);
        try build_env.build(app_path);

        const drained = try build_env.drainReports();
        defer build_env.freeDrainedReports(drained);
        var text: std.Io.Writer.Allocating = .init(gpa);
        defer text.deinit();
        var titles: std.Io.Writer.Allocating = .init(gpa);
        defer titles.deinit();
        for (drained) |module_reports| {
            for (module_reports.reports) |*report| {
                try reporting.renderReportToPlain(report, &text.writer, reporting.ReportingConfig.initForTesting());
                try titles.writer.print("{s}: {s}\n", .{ std.fs.path.basename(module_reports.abs_path), report.title });
            }
        }
        errdefer std.debug.print("{s} check reported:\n{s}\n", .{ @tagName(run), text.written() });
        try std.testing.expectEqualStrings(expected, titles.written());
        switch (run) {
            .cold => cold_text = try text.toOwnedSlice(),
            .warm => {
                try std.testing.expect(manager.getStats().hits > 0);
                try std.testing.expectEqualStrings(cold_text.?, text.written());
            },
        }
    }
}

test "definitions whose inferred types hold themselves are used from another module" {
    try expectReports(&.{
        .{
            .name = "Lib.roc",
            .text =
            \\Lib := [].{
            \\    returns_itself = |_| returns_itself
            \\    applies_itself = |x| x(x)
            \\    pair = |n| (n + 1.U64, pair(n))
            \\    lists = |n| if n == 0.U64 { [] } else { [lists(n - 1)] }
            \\    record = |n| { n: n + 1.U64, rest: [record(n)] }
            \\    thunk = |n| { n: n + 1.U64, next: |m| thunk(n + m + 1.U64) }
            \\    tags = |n| if n == 0.U64 { Nil } else { Cons(n, tags(n - 1)) }
            \\    even = |n| [odd(n + 1.U64)]
            \\    odd = |n| [even(n + 1.U64)]
            \\}
            ,
        },
        .{
            .name = "App.roc",
            .text =
            \\import Lib
            \\
            \\App := [].{
            \\    a = (Lib.returns_itself({}), Lib.returns_itself({}), Lib.returns_itself)
            \\    b = (Lib.applies_itself(|y| y), Lib.applies_itself, Lib.applies_itself)
            \\    c = (Lib.pair(1), Lib.pair(2), Lib.pair)
            \\    d = List.len(Lib.lists(1)) + List.len(Lib.lists(2))
            \\    e = (Lib.record(1), Lib.record(2).rest, Lib.record)
            \\    f = ((Lib.thunk(1).next)(2), Lib.thunk(2), Lib.thunk)
            \\    g = (Lib.tags(1), Lib.tags(2), Lib.tags)
            \\    h = (Lib.even(1), Lib.odd(1), Lib.even(2), Lib.odd(2))
            \\    checked : Str
            \\    checked = 1.U64
            \\}
            ,
        },
    },
        \\App.roc: Type Mismatch
        \\Lib.roc: Infinite Type
        \\Lib.roc: Infinite Type
        \\Lib.roc: Infinite Type
        \\Lib.roc: Infinite Type
        \\Lib.roc: Anonymous Recursion
        \\Lib.roc: Anonymous Recursion
        \\Lib.roc: Anonymous Recursion
        \\Lib.roc: Infinite Type
        \\
    );
}

test "definitions whose inferred types hold themselves are used again in their own module" {
    try expectReports(&.{.{
        .name = "App.roc",
        .text =
        \\App := [].{
        \\    pair = |n| (n + 1.U64, pair(n))
        \\    record = |n| { n: n + 1.U64, rest: [record(n)] }
        \\    even = |n| [odd(n + 1.U64)]
        \\    odd = |n| [even(n + 1.U64)]
        \\    a = (pair(1), pair(2), pair)
        \\    b = (record(1), record(2).rest, record)
        \\    c = (even(1), odd(1), even(2), odd(2))
        \\    checked : Str
        \\    checked = 1.U64
        \\}
        ,
    }},
        \\App.roc: Type Mismatch
        \\App.roc: Infinite Type
        \\App.roc: Anonymous Recursion
        \\App.roc: Infinite Type
        \\App.roc: Infinite Type
        \\App.roc: Anonymous Recursion
        \\App.roc: Infinite Type
        \\
    );
}

test "aliases that name one another are used from another module's annotations" {
    try expectReports(&.{
        .{
            .name = "Lib.roc",
            .text =
            \\Lib := [].{
            \\    Ground : { a : U64, b : List(Str) }
            \\    A : { b : Lib.B, ground : Lib.Ground }
            \\    B : List(Lib.A)
            \\    X : Lib.Y
            \\    Y : Lib.X
            \\    M(a) : { v : a, n : Lib.N(a) }
            \\    N(a) : [End, More(Lib.M(a), Lib.M(U64))]
            \\    f : Lib.A, Lib.A, Lib.B -> Lib.Ground
            \\    f = |a, _, _| a.ground
            \\    g : Lib.M(U64), Lib.M(U64), Lib.M(Str), Lib.N(U64) -> Lib.M(U64)
            \\    g = |m, _, _, _| m
            \\}
            ,
        },
        .{
            .name = "App.roc",
            .text =
            \\import Lib
            \\
            \\App := [].{
            \\    a : Lib.A, Lib.B, Lib.A -> Lib.A
            \\    a = |x, _, _| x
            \\    b : Lib.M(U64), Lib.M(U64), Lib.N(Str), Lib.N(Str) -> Lib.M(U64)
            \\    b = |m, _, _, _| m
            \\    c : Lib.X, Lib.Y, Lib.X -> Lib.Y
            \\    c = |x, _, _| x
            \\    d = (Lib.f, Lib.f, Lib.g, Lib.g)
            \\    checked : Str
            \\    checked = 1.U64
            \\}
            ,
        },
    },
        \\App.roc: Type Mismatch
        \\Lib.roc: Mutually Recursive Type Aliases
        \\Lib.roc: Mutually Recursive Type Aliases
        \\Lib.roc: Mutually Recursive Type Aliases
        \\Lib.roc: Mutually Recursive Type Aliases
        \\Lib.roc: Mutually Recursive Type Aliases
        \\Lib.roc: Mutually Recursive Type Aliases
        \\
    );
}

test "aliases that name themselves are used from another module's annotations" {
    try expectReports(&.{
        .{
            .name = "Lib.roc",
            .text =
            \\module [Rec, Items, Param, Fn, Arg, rec, items, param, func, arg]
            \\
            \\Holder(a) := [Holder(a)]
            \\Rec : { next : Rec, ground : { a : U64, b : Str } }
            \\Items : List(Items)
            \\Param(a) : { v : a, next : Param(a) }
            \\Fn : U64 -> Fn
            \\Arg : Holder(Arg)
            \\rec : Rec, Rec -> Rec
            \\rec = |x, _| x
            \\items : Items, Items -> U64
            \\items = |x, _| List.len(x)
            \\param : Param(U64), Param(U64) -> U64
            \\param = |x, _| x.v
            \\func : Fn, Fn -> Fn
            \\func = |x, _| x
            \\arg : Arg, Arg -> Arg
            \\arg = |x, _| x
            ,
        },
        .{
            .name = "App.roc",
            .text =
            \\import Lib
            \\
            \\App := [].{
            \\    a : Lib.Rec, Lib.Rec, Lib.Items -> Lib.Items
            \\    a = |_, _, x| x
            \\    b : Lib.Param(U64), Lib.Param(U64), Lib.Param(Str) -> U64
            \\    b = |x, _, _| x.v
            \\    c : Lib.Fn, Lib.Arg, Lib.Arg, Lib.Fn -> Lib.Fn
            \\    c = |x, _, _, _| x
            \\    d = (Lib.rec, Lib.items([], []), Lib.param, Lib.func, Lib.arg)
            \\    e = (Lib.rec, Lib.items([], []), Lib.param, Lib.func, Lib.arg)
            \\    checked : Str
            \\    checked = 1.U64
            \\}
            ,
        },
    },
        \\App.roc: Type Mismatch
        \\Lib.roc: Module Header Deprecated
        \\Lib.roc: Recursive Alias
        \\Lib.roc: Recursive Alias
        \\Lib.roc: Recursive Alias
        \\Lib.roc: Recursive Alias
        \\Lib.roc: Recursive Alias
        \\
    );
}
