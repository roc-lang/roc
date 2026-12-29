//! Filling the type tables of another object's workers reads each one's
//! procedure, input layout and needs list, not its signature (design.md "Type
//! Tables"). So the workers of other objects whose signature a unit's
//! lowering sets up are those its own code names, however many tables of
//! further workers their tables lead to.
const std = @import("std");
const base = @import("base");
const compiler_identity = @import("compiler_identity");
const check = @import("check");
const eval = @import("eval");
const lir = @import("lir");
const boxy = @import("postcheck").Boxy;
const roc_target = @import("roc_target");
const static_data_exports = @import("static_data");
const CoreCtx = @import("ctx").CoreCtx;
const Coordinator = @import("../coordinator.zig").Coordinator;
const is_freestanding = @import("../threading.zig").is_freestanding;

const Artifact = check.CheckedArtifact.CheckedModuleArtifact;

/// Each function's table names the table of the function it calls, at a type
/// of its own, down to `last`.
const chain_module =
    \\Chain :: [].{
    \\    deep : a -> Str
    \\    deep = |x| Chain.first([x])
    \\    shallow : a -> Str
    \\    shallow = |x| Chain.last([x])
    \\    first : a -> Str
    \\    first = |x| Chain.second((x, x))
    \\    second : a -> Str
    \\    second = |x| Chain.third([x])
    \\    third : a -> Str
    \\    third = |x| Chain.fourth((x, x))
    \\    fourth : a -> Str
    \\    fourth = |x| Chain.last([x])
    \\    last : a -> Str
    \\    last = |x| Str.inspect(x)
    \\}
;

const echo_platform = [_]struct { path: []const u8, source: []const u8 }{
    .{ .path = ".roc_echo_platform/main.roc", .source =
    \\platform ""
    \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
    \\    exposes [Echo]
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\    hosted { "roc_echo_line": Echo.line! }
    \\import Echo
    \\main_for_host! : List(Str) => I8
    \\main_for_host! = |args|
    \\    match main!(args) {
    \\        Ok({}) => 0
    \\        Err(Exit(code)) => code
    \\        Err(_) => 1
    \\    }
    },
    .{ .path = ".roc_echo_platform/Echo.roc", .source =
    \\Echo := [].{
    \\    line! : Str => {}
    \\}
    },
};

/// Append `artifact` to `order` after every unit it depends on.
fn appendAfterDependencies(allocator: std.mem.Allocator, coord: *Coordinator, artifact: *const Artifact, placed: *std.AutoHashMapUnmanaged([32]u8, void), order: *std.ArrayList(*const Artifact)) (std.mem.Allocator.Error || error{TestUnexpectedResult})!void {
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

/// The app under test, which calls the function of `chain_module` named in
/// place of `CALLEE`.
const app_module =
    \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
    \\import pf.Echo
    \\import Chain
    \\main! = |args| {
    \\    Echo.line!(Chain.CALLEE(args.len()))
    \\    Ok({})
    \\}
;

test "a unit sets up no signature of an imported worker that only type tables name" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var deep: boxy.Lower.Timing = undefined;
    var shallow: boxy.Lower.Timing = undefined;
    for ([_][]const u8{ "deep", "shallow" }, [_]*boxy.Lower.Timing{ &deep, &shallow }) |callee, timing| {
        var tmp_dir = std.testing.tmpDir(.{});
        defer tmp_dir.cleanup();
        for (echo_platform) |file| {
            if (std.fs.path.dirname(file.path)) |dir| try tmp_dir.dir.createDirPath(io, dir);
            try tmp_dir.dir.writeFile(io, .{ .sub_path = file.path, .data = file.source });
        }
        try tmp_dir.dir.writeFile(io, .{ .sub_path = "Chain.roc", .data = chain_module });
        const app_source = try std.mem.replaceOwned(u8, allocator, app_module, "CALLEE", callee);
        defer allocator.free(app_source);
        try tmp_dir.dir.writeFile(io, .{ .sub_path = "main.roc", .data = app_source });
        const app_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", allocator);
        defer allocator.free(app_path);
        var builtin_modules = try eval.BuiltinModules.init(allocator, io);
        defer builtin_modules.deinit();
        var coord = try Coordinator.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), &builtin_modules, compiler_identity.compatibilityId(), null, CoreCtx.os(allocator, allocator, io), .boxy);
        defer coord.deinit();
        coord.enable_hosted_transform = true;
        var arena = base.SingleThreadArena.init(allocator);
        defer arena.deinit();
        try coord.start();
        try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path });
        try coord.coordinatorLoop();
        try coord.finishCheckedProgram(.executable_artifacts);
        try std.testing.expect(!coord.hasUserErrors());

        const app = coord.appRootCheckedArtifact();
        var placed: std.AutoHashMapUnmanaged([32]u8, void) = .empty;
        defer placed.deinit(allocator);
        var order: std.ArrayList(*const Artifact) = .empty;
        defer order.deinit(allocator);
        try appendAfterDependencies(allocator, &coord, app, &placed, &order);
        try std.testing.expect(order.items[order.items.len - 1] == app);

        const views = try allocator.alloc(check.CheckedArtifact.ImportedModuleView, order.items.len);
        defer allocator.free(views);
        for (order.items, views) |artifact, *view| view.* = check.CheckedArtifact.importedView(artifact);
        var names = try lir.CheckedPipeline.BoxyModuleNames.fromViews(allocator, views);
        defer names.deinit(allocator);
        var interfaces = lir.CheckedPipeline.BoxyExportInterfaces.init(allocator, io);
        defer interfaces.deinit();
        for (order.items) |artifact| {
            // The app's unit is the last one lowered.
            timing.* = .{ .std_io = io };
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
                .timing = timing,
            });
            defer unit.lir_result.deinit();
            defer unit.runtime_schemas.deinit();
            defer static_data_exports.deinitStaticData(allocator, unit.static_data);
            defer if (unit.retained) |retained| retained.deinit();
            try interfaces.putUnit(&unit.lir_result);
        }
    }
    // `deep` leads to a table for each function of the chain.
    try std.testing.expect(deep.tables_filled >= shallow.tables_filled + 4);
    // The app calls one function of the chain in either case.
    try std.testing.expect(shallow.imported_workers != 0);
    try std.testing.expectEqual(shallow.imported_workers, deep.imported_workers);
}
