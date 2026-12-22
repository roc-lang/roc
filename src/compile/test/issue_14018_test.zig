//! Regression test for https://github.com/roc-lang/roc/issues/14018.
//!
//! `Data` declares polymorphic constants (`initial_tab`, `store`, `cells`)
//! and `paged_back`, a stored list of writes whose closures read them. `App`
//! imports `Data` and reads those same constants at the same types, so it
//! holds instance roots of its own for them. `Data`'s stored `paged_back`
//! restores those instances through roots in `Data`'s own import closure,
//! so every module its recipe names lies in that closure, and lowering
//! `Data`'s Boxy module unit (as `roc build` does after compile-time
//! evaluation) succeeds.
const std = @import("std");
const base = @import("base");
const compiler_identity = @import("compiler_identity");
const check = @import("check");
const eval = @import("eval");
const lir = @import("lir");
const roc_target = @import("roc_target");
const static_data_exports = @import("static_data");
const CoreCtx = @import("ctx").CoreCtx;
const Coordinator = @import("../coordinator.zig").Coordinator;
const is_freestanding = @import("../threading.zig").is_freestanding;

const Artifact = check.CheckedArtifact.CheckedModuleArtifact;

const files = [_]struct { path: []const u8, source: []const u8 }{
    .{ .path = "main.roc", .source =
    \\app [main] { pf: platform "./platform/main.roc" }
    \\
    \\import pf.Lib
    \\import App
    \\
    \\main : Lib.Program
    \\main = App.program
    },
    .{ .path = "Data.roc", .source =
    \\import pf.Lib
    \\
    \\Data := [Rows].{
    \\    initial_tab = Overview
    \\
    \\    store = Lib.store2(Data.Rows, Data.initial_tab, 0.U64)
    \\
    \\    cells = Data.store.cells()
    \\
    \\    paged_back : List(Lib.Write(_))
    \\    paged_back = [Data.cells.page.update(|page| if (page > 0) page - 1 else 0)]
    \\}
    },
    .{ .path = "App.roc", .source =
    \\import pf.Lib
    \\import Data
    \\
    \\App := [].{
    \\    program : Lib.Program
    \\    program = Lib.program_store(
    \\        {},
    \\        |_boot| Data.store,
    \\        |_boot| Lib.page(
    \\            Lib.does(Data.paged_back),
    \\            Data.cells.tab.signal().map(|tab| if (tab == Data.initial_tab) "overview" else "viewer"),
    \\        ),
    \\    )
    \\}
    },
    .{ .path = "platform/main.roc", .source =
    \\platform ""
    \\    requires {} { main : Lib.Program }
    \\    exposes [Lib]
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\
    \\import Lib
    \\
    \\main_for_host! : () => Str
    \\main_for_host! = || {
    \\    run = main.run
    \\    run()
    \\}
    },
    .{ .path = "platform/Lib.roc", .source =
    \\Lib := [].{
    \\    Write(st) :: { apply : (st -> st) }
    \\
    \\    Signal(ctx, a) := { read : (ctx -> a) }.{
    \\        map : Signal(ctx, a), (a -> b) -> Signal(ctx, b)
    \\        map = |{ read }, f| { read: |env| f(read(env)) }
    \\    }
    \\
    \\    Cell(st, a) := { get : (st -> a), modify : (st, (a -> a) -> st) }.{
    \\        update : Cell(st, a), (a -> a) -> Write(st)
    \\        update = |c, f| {
    \\            m = c.modify
    \\            { apply: |st| m(st, f) }
    \\        }
    \\
    \\        signal : Cell(st, a) -> Signal(st, a)
    \\        signal = |c| { read: c.get }
    \\    }
    \\
    \\    Stored(tag, st) :: { st : st }
    \\
    \\    Store(st, h) := { init : st, cells : h }.{
    \\        cells : Store(st, h) -> h
    \\        cells = |s| s.cells
    \\    }
    \\
    \\    store2 : tag, a, b -> Store(Stored(tag, { tab : a, page : b }), { tab : Cell(Stored(tag, { tab : a, page : b }), a), page : Cell(Stored(tag, { tab : a, page : b }), b) })
    \\    store2 = |_tag, a, b| {
    \\        init: { st: { tab: a, page: b } },
    \\        cells: {
    \\            tab: { get: |w| w.st.tab, modify: |w, f| { st: { tab: f(w.st.tab), page: w.st.page } } },
    \\            page: { get: |w| w.st.page, modify: |w, f| { st: { tab: w.st.tab, page: f(w.st.page) } } },
    \\        },
    \\    }
    \\
    \\    Handler(st) :: { run : (st -> st) }
    \\
    \\    does : List(Write(st)) -> Handler(st)
    \\    does = |writes| { run: |s| writes.fold(s, |acc, w| (w.apply)(acc)) }
    \\
    \\    Elem(st) := { click : Handler(st), text : Signal(st, Str) }
    \\
    \\    page : Handler(st), Signal(st, Str) -> Elem(st)
    \\    page = |click, text| { click, text }
    \\
    \\    Program := { run : (() -> Str) }
    \\
    \\    program_store : boot, (boot -> Store(st, h)), (boot -> Elem(st)) -> Program
    \\    program_store = |boot, mk, view| {
    \\        run: || {
    \\            st = mk(boot)
    \\            elem = view(boot)
    \\            click = elem.click.run
    \\            read = elem.text.read
    \\            read(click(st.init))
    \\        },
    \\    }
    \\}
    },
};

/// Append `artifact` to `order` after every unit it depends on.
fn appendAfterDependencies(
    allocator: std.mem.Allocator,
    coord: *Coordinator,
    artifact: *const Artifact,
    placed: *std.AutoHashMapUnmanaged([32]u8, void),
    order: *std.ArrayList(*const Artifact),
) (std.mem.Allocator.Error || error{TestUnexpectedResult})!void {
    if ((try placed.getOrPut(allocator, artifact.key.bytes)).found_existing) return;
    const dependency_keys = try coord.unitDependencyKeys(allocator, artifact);
    defer allocator.free(dependency_keys);
    for (dependency_keys) |key| {
        const dependency = coord.checkedArtifactByKey(.{ .bytes = key }) orelse return error.TestUnexpectedResult;
        // A module with platform requirements has no unit of its own.
        if (dependency.platform_type_inputs.requirements.items().len != 0) continue;
        try appendAfterDependencies(allocator, coord, dependency, placed, order);
    }
    try order.append(allocator, artifact);
}

test "issue 14018: a stored constant's recipe restores polymorphic instances through its own module's roots" {
    if (is_freestanding) return error.SkipZigTest;
    const boxy = @import("postcheck").Boxy;
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    // Which module's instance root comes first follows the modules' checked
    // keys, so the program is built several times, each with a different
    // comment in `App.roc`; every variant must lower cleanly.
    for (0..8) |variant| {
        var tmp_dir = std.testing.tmpDir(.{});
        defer tmp_dir.cleanup();
        for (files) |file| {
            if (std.fs.path.dirname(file.path)) |dir| try tmp_dir.dir.createDirPath(io, dir);
            const source = if (std.mem.eql(u8, file.path, "App.roc"))
                try std.fmt.allocPrint(allocator, "{s}\n# variant {d}\n", .{ file.source, variant })
            else
                try allocator.dupe(u8, file.source);
            defer allocator.free(source);
            try tmp_dir.dir.writeFile(io, .{ .sub_path = file.path, .data = source });
        }
        const app_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", allocator);
        defer allocator.free(app_path);

        // Check and evaluate the app, then lower every module's Boxy unit
        // after the units it depends on.
        var builtin_modules = try eval.BuiltinModules.init(allocator, io);
        defer builtin_modules.deinit();
        var coord = try Coordinator.init(
            allocator,
            .single_threaded,
            1,
            roc_target.RocTarget.detectNative(),
            &builtin_modules,
            compiler_identity.compatibilityId(),
            null,
            CoreCtx.os(allocator, allocator, io),
            .boxy,
        );
        defer coord.deinit();
        coord.enable_hosted_transform = true;
        var arena = base.SingleThreadArena.init(allocator);
        defer arena.deinit();
        try coord.start();
        try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path });
        try coord.coordinatorLoop();
        try std.testing.expect(!coord.hasUserErrors());
        try coord.finishCheckedProgram(.executable_artifacts);
        try std.testing.expect(!coord.hasUserErrors());

        const app = coord.appRootCheckedArtifact();
        var placed: std.AutoHashMapUnmanaged([32]u8, void) = .empty;
        defer placed.deinit(allocator);
        var order: std.ArrayList(*const Artifact) = .empty;
        defer order.deinit(allocator);
        try appendAfterDependencies(allocator, &coord, app, &placed, &order);

        const views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, order.items.len);
        defer allocator.free(views);
        for (order.items, views) |artifact, *view| view.* = check.CheckedArtifact.importedView(artifact);
        var names = try lir.CheckedPipeline.BoxyModuleNames.fromViews(allocator, views);
        defer names.deinit(allocator);
        var interfaces = lir.CheckedPipeline.BoxyExportInterfaces.init(allocator, io);
        defer interfaces.deinit();
        for (order.items) |artifact| {
            var unit = try boxy.run(allocator, .{
                .modules = .{ .root = check.CheckedArtifact.loweringView(artifact), .imports = try coord.collectImportedArtifactViews(arena.allocator(), artifact) },
                .roots = .{ .requests = &.{} },
                .target_usize = base.target.TargetUsize.native,
                .unit = .{ .module = .{
                    .imports = &interfaces,
                    .root = false,
                    .names = &names,
                    .hosted_bindings = try coord.libraryHostedBindings(artifact, arena.allocator()),
                } },
            });
            defer unit.lir_result.deinit();
            defer unit.runtime_schemas.deinit();
            defer static_data_exports.deinitStaticData(allocator, unit.static_data);
            defer if (unit.retained) |retained| retained.deinit();
            try interfaces.putUnit(&unit.lir_result);
        }
    }
}
