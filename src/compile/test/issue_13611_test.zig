//! Regression test for https://github.com/roc-lang/roc/issues/13611.
//!
//! `store` is a polymorphic constant whose phantom `tag` argument (the `Vis`
//! tag) no use fixes. `page` holds a handler whose closure captures the
//! writes of a cell of that store, so their type names the unfixed `tag`,
//! but only where their representation never stores it: as a phantom
//! nominal argument, and inside a function type of an empty list. The
//! handler needs no type table, and compile-time evaluation stores it and
//! restores it where `program` reads `page`.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

test "issue 13611: a stored handler's captures name a phantom variable no use fixes" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(io, "platform");
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "main.roc", .data =
        \\app [main] { pf: platform "./platform/main.roc" }
        \\
        \\import pf.Lib
        \\import Mini
        \\
        \\main : Lib.Program
        \\main = Mini.program
    });
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "Mini.roc", .data =
        \\import pf.Lib
        \\
        \\Mini := [Vis].{
        \\    store = Lib.store_of(Vis, Lib.cell1(Bool.True))
        \\    cells = Mini.store.cells
        \\
        \\    program : Lib.Program
        \\    program = Lib.program_store(|_| Mini.store, |_| page)
        \\}
        \\
        \\page : Lib.Elem(Lib.Root(_))
        \\page = Lib.button(Lib.does([Mini.cells.late.update(Bool.not)]))
    });
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "platform/main.roc", .data =
        \\platform ""
        \\    requires {} { main : Lib.Program }
        \\    exposes [Lib]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\
        \\import Lib
        \\
        \\main_for_host! : {} => Str
        \\main_for_host! = |_| {
        \\    run = main.run
        \\    run({})
        \\}
    });
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "platform/Lib.roc", .data =
        \\Lib := [].{
        \\    Write(st) :: { apply : (st -> st), later : List((st -> st)) }
        \\
        \\    Cell(st, a) := { get : (st -> a), modify : (st, (a -> a) -> st) }.{
        \\        update : Cell(st, a), (a -> a) -> Write(st)
        \\        update = |c, f| {
        \\            m = c.modify
        \\            { apply: |st| m(st, f), later: [] }
        \\        }
        \\    }
        \\
        \\    Cells(whole, st, h) := { init : st, make : (U64, (whole -> st), (whole, (st -> st) -> whole) -> h) }
        \\
        \\    Stored(tag, st) :: { st : st }
        \\
        \\    Store(st, h) := { init : st, cells : h }
        \\
        \\    store_of : tag, Cells(Stored(tag, st), st, h) -> Store(Stored(tag, st), h)
        \\    store_of = |_tag, d| {
        \\        m = d.make
        \\        { init: { st: d.init }, cells: m(0, |w| w.st, |w, f| { st: f(w.st) }) }
        \\    }
        \\
        \\    cell1 : a -> Cells(whole, a, { late : Cell(whole, a) })
        \\    cell1 = |init| { init, make: |_base, get, over| { late: { get, modify: |w, f| over(w, f) } } }
        \\
        \\    StoreReach(ctx, st) : { get : (ctx -> st), over : (ctx, (st -> st) -> ctx) }
        \\
        \\    Root(st) := { store : st }.{
        \\        store : () -> StoreReach(Root(st), st)
        \\        store = || {
        \\            get: |r| r.store,
        \\            over: |r, f| {
        \\                { store: held } = r
        \\                Root.{ store: f(held) }
        \\            },
        \\        }
        \\    }
        \\
        \\    HandlerOf(ctx, p) := { run : (ctx, p -> ctx) }
        \\
        \\    store_handler : (p -> List(Write(st))) -> HandlerOf(ctx, p)
        \\        where [ctx.store : () -> StoreReach(ctx, st)]
        \\    store_handler = |decide| {
        \\        Ctx : ctx
        \\        store_over = Ctx.store().over
        \\        { run: |e, p| store_over(e, |st| decide(p).fold(st, |acc, w| (w.apply)(acc))) }
        \\    }
        \\
        \\    does : List(Write(st)) -> HandlerOf(ctx, p)
        \\        where [ctx.store : () -> StoreReach(ctx, st)]
        \\    does = |writes| store_handler(|_| writes)
        \\
        \\    Elem(ctx) := { clicks : List(HandlerOf(ctx, {})) }
        \\
        \\    button : HandlerOf(ctx, {}) -> Elem(ctx)
        \\    button = |h| { clicks: [h] }
        \\
        \\    Program := { run : ({} -> Str) }
        \\
        \\    program_store : ({} -> Store(st, h)), ({} -> Elem(Root(st))) -> Program
        \\    program_store = |mk, page| {
        \\        run: |_| {
        \\            st = mk({})
        \\            elem = page({})
        \\            root = elem.clicks.fold(Root.{ store: st.init }, |r, h| {
        \\                run = h.run
        \\                run(r, {})
        \\            })
        \\            { store: _ } = root
        \\            "done"
        \\        },
        \\    }
        \\}
    });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(main_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build_env.deinit();

    try build_env.build(main_path);

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var errors: usize = 0;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            switch (report.severity) {
                .runtime_error, .fatal => errors += 1,
                .warning => {},
            }
        }
    }
    try std.testing.expectEqual(@as(usize, 0), errors);
}
