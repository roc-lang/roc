//! Regression test for https://github.com/roc-lang/roc/issues/13620.
//!
//! `store` is a polymorphic constant: its cell starts at `Hidden`, so its
//! tag row stays open. `cells` reads it, and `view` reads `cells` at the
//! closed union its `match` gives it. The platform requires `main`, a value
//! holding functions, which compile-time evaluation finishes before the
//! instances of `store` and `cells` at that union. Reading those instances
//! from `main`'s functions must still give each one its closed type.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

test "issue 13620: a function-holding constant reads a polymorphic constant's closed instance" {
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
        \\    store = Lib.store_of(Vis, Lib.cell(Hidden))
        \\    cells = Mini.store.cells
        \\
        \\    view : {} -> Lib.Signal(_, Str)
        \\    view = |_| Mini.cells.late.signal().map(|s| match s {
        \\        Shown => "shown"
        \\        Hidden => "hidden"
        \\    })
        \\
        \\    program : Lib.Program
        \\    program = Lib.program_store(|_| Mini.store, |_| Mini.view({}))
        \\}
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
        \\    Signal(ctx, a) := { read : (ctx -> a) }.{
        \\        map : Signal(ctx, a), (a -> b) -> Signal(ctx, b)
        \\        map = |{ read }, f| { read: |env| f(read(env)) }
        \\    }
        \\
        \\    Cell(st, a) := { get : (st -> a) }.{
        \\        signal : Cell(st, a) -> Signal(st, a)
        \\        signal = |c| { read: c.get }
        \\    }
        \\
        \\    Cells(whole, st, h) := { init : st, count : U64, make : (U64, (whole -> st) -> h) }
        \\
        \\    limit : U64
        \\    limit = 100
        \\
        \\    Stored(tag, st) :: { st : st }
        \\
        \\    Store(st, h) := { init : st, cells : h }
        \\
        \\    store_of : tag, Cells(Stored(tag, st), st, h) -> Store(Stored(tag, st), h)
        \\    store_of = |_tag, d| {
        \\        if d.count > limit crash "${d.count.to_str()} ${limit.to_str()}"
        \\        m = d.make
        \\        { init: { st: d.init }, cells: m(0, |w| w.st) }
        \\    }
        \\
        \\    cell : a -> Cells(whole, a, { late : Cell(whole, a) })
        \\    cell = |init| { init, count: 1, make: |_base, get| { late: { get } } }
        \\
        \\    Program := { run : ({} -> Str) }
        \\
        \\    program_store : ({} -> Store(st, h)), ({} -> Signal(st, Str)) -> Program
        \\    program_store = |mk, v| {
        \\        run: |_| {
        \\            st = mk({})
        \\            r = v({}).read
        \\            r(st.init)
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
