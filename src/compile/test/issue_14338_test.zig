//! Regression test for https://github.com/roc-lang/roc/issues/14338.
//!
//! A module's cache entry names only that module and what it imports, whichever
//! other modules were built along with it: a later program that reuses the
//! entry without those other modules lowers.

const std = @import("std");
const base = @import("base");
const check = @import("check");
const compiler_identity = @import("compiler_identity");
const eval = @import("eval");
const lir = @import("lir");
const roc_target = @import("roc_target");
const CoreCtx = @import("ctx").CoreCtx;

const CacheManager = @import("../cache_manager.zig").CacheManager;
const coordinator = @import("../coordinator.zig");
const Coordinator = coordinator.Coordinator;
const is_freestanding = @import("../threading.zig").is_freestanding;

const Allocator = std.mem.Allocator;
const CheckedArtifact = check.CheckedArtifact;

const platform_main =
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
;

const platform_echo =
    \\Echo := [].{
    \\    line! : Str => {}
    \\}
;

/// How many independent pairs of a constants module `M<n>` and a module
/// `Copy<n>` copying one of its constants the program has. Modules are ordered
/// by their content-derived keys, which also cover the compiler's identity, so
/// one pair tests only whichever order its two keys happen to have.
const pair_count = 16;

/// Imports nothing, so `rec` can only read constants of its own module.
fn constantsSource(gpa: Allocator, index: usize) Allocator.Error![]u8 {
    return std.fmt.allocPrint(gpa,
        \\M{d} := [].{{
        \\    one : Str -> I64
        \\    one = |_| 1
        \\
        \\    tag : [One(I64), Two(Str)]
        \\    tag = One(2)
        \\
        \\    pick : Str -> [One(I64), Two(Str)]
        \\    pick = |_| tag
        \\
        \\    rec : I64
        \\    rec = one("") + match pick("") {{ One(_) => 5, _ => 2 }}
        \\}}
    , .{index});
}

fn copySource(gpa: Allocator, index: usize) Allocator.Error![]u8 {
    return std.fmt.allocPrint(gpa,
        \\import M{d}
        \\
        \\Copy{d} := [].{{
        \\    copy = M{d}.tag
        \\}}
    , .{ index, index, index });
}

const AppVersion = enum { importing_copies, without_copies };

/// An app printing every `M<n>.rec`. One version also imports every `Copy<n>`;
/// the other instead expects the value of every `M<n>.rec`.
fn appSource(gpa: Allocator, version: AppVersion) Allocator.Error![]u8 {
    var source = std.ArrayList(u8).empty;
    errdefer source.deinit(gpa);
    try source.appendSlice(gpa,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\
    );
    for (0..pair_count) |index| {
        try source.print(gpa, "import M{d}\n", .{index});
        if (version == .importing_copies) try source.print(gpa, "import Copy{d}\n", .{index});
    }
    try source.appendSlice(gpa, "main! = |_args| {\n");
    for (0..pair_count) |index| try source.print(gpa, "    Echo.line!(Str.inspect(M{d}.rec))\n", .{index});
    try source.appendSlice(gpa, "    Ok({})\n}\n");
    if (version == .without_copies) {
        for (0..pair_count) |index| try source.print(gpa, "expect M{d}.rec == 6\n", .{index});
    }
    return source.toOwnedSlice(gpa);
}

const LowerError = Allocator.Error ||
    eval.BuiltinModules.InitError ||
    std.Thread.SpawnError ||
    Coordinator.AppDiscoveryError ||
    coordinator.CoordinatorError ||
    lir.CheckedPipeline.LowerResourceError ||
    error{ TestUnexpectedResult, TestExpectedEqual };

const Demand = enum {
    /// The platform's entrypoints, as `roc build` lowers them.
    entrypoints,
    /// The app's top-level expects, as `roc test` lowers them.
    expects,
};

/// Lower the app against `cache_dir` and return the cache hits.
fn lowerWithCache(gpa: Allocator, cache_dir: []const u8, app_path: []const u8, demand: Demand) LowerError!u32 {
    const roc_ctx = CoreCtx.os(gpa, gpa, std.testing.io);
    var cache_manager = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = cache_dir }, roc_ctx);
    defer cache_manager.deinit();
    var builtin_modules = try eval.BuiltinModules.init(gpa, std.testing.io);
    defer builtin_modules.deinit();
    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        &builtin_modules,
        compiler_identity.compiler_compatibility_id,
        &cache_manager,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    try coord.start();
    try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try expectNoErrors(&coord);

    const app = coord.appRootCheckedArtifact();
    var expects = std.ArrayList(CheckedArtifact.RootRequest).empty;
    defer expects.deinit(gpa);
    var metadata = std.ArrayList(lir.CheckedPipeline.RootTestPlanMetadata).empty;
    defer metadata.deinit(gpa);
    switch (demand) {
        .entrypoints => coord.runtime_lowering = .{ .target = .{} },
        .expects => {
            for (app.root_requests.requests.items()) |request| {
                if (request.kind != .test_expect) continue;
                const index: u32 = @intCast(expects.items.len);
                try expects.append(gpa, request);
                try metadata.append(gpa, .{
                    .request_index = index,
                    .root_order = request.order,
                    .result_index = index,
                    .module_index = 0,
                    .root_index = index,
                });
            }
            try std.testing.expectEqual(@as(usize, pair_count), expects.items.len);
            coord.runtime_lowering = .{
                .target = .{ .inline_expects = .run },
                .root_module = app,
                .explicit_roots = .{ .requests = expects.items, .test_plan_metadata = metadata.items },
            };
        },
    }
    try coord.finishCheckedProgram(.executable_artifacts);
    try expectNoErrors(&coord);

    const session = &coord.program_session.?;
    var runtime = try session.takeRuntime(gpa, session.runtime_roots, coord.runtime_lowering.?.target);
    defer runtime.deinit();
    if (demand == .expects) try std.testing.expectEqual(@as(usize, pair_count), runtime.lir_result.root_procs.items.len);
    return coord.getBuildStats().cache_hits;
}

fn expectNoErrors(coord: *Coordinator) error{TestUnexpectedResult}!void {
    if (!coord.hasUserErrors()) return;
    var reports = coord.iterReports();
    while (reports.next()) |entry| std.debug.print("unexpected report: {s}\n", .{entry.report.title});
    return error.TestUnexpectedResult;
}

// repro for https://github.com/roc-lang/roc/issues/14338
test "issue 14338: a cached module lowers without a module it was once built along with" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(io, "cache");
    try tmp_dir.dir.createDirPath(io, "app/.roc_echo_platform");
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "app/.roc_echo_platform/main.roc", .data = platform_main });
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "app/.roc_echo_platform/Echo.roc", .data = platform_echo });
    for (0..pair_count) |index| {
        var path_buffer: [32]u8 = undefined;
        const constants = try constantsSource(gpa, index);
        defer gpa.free(constants);
        try tmp_dir.dir.writeFile(io, .{ .sub_path = try std.fmt.bufPrint(&path_buffer, "app/M{d}.roc", .{index}), .data = constants });
        const copy = try copySource(gpa, index);
        defer gpa.free(copy);
        try tmp_dir.dir.writeFile(io, .{ .sub_path = try std.fmt.bufPrint(&path_buffer, "app/Copy{d}.roc", .{index}), .data = copy });
    }
    const importing_copies = try appSource(gpa, .importing_copies);
    defer gpa.free(importing_copies);
    const without_copies = try appSource(gpa, .without_copies);
    defer gpa.free(without_copies);
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "app/main.roc", .data = importing_copies });
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(io, "cache", gpa);
    defer gpa.free(cache_dir);
    const app_path = try tmp_dir.dir.realPathFileAlloc(io, "app/main.roc", gpa);
    defer gpa.free(app_path);

    _ = try lowerWithCache(gpa, cache_dir, app_path, .entrypoints);

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "app/main.roc", .data = without_copies });
    const cache_hits = try lowerWithCache(gpa, cache_dir, app_path, .expects);
    try std.testing.expect(cache_hits > 0);
}
