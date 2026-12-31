//! Issue 13662 (and 13606): two packages that hold byte-identical modules
//! give those modules one checked identity and an artifact each. A constant
//! that reads a constant of such a module must find it complete in whichever
//! of the artifacts it is read from.

const std = @import("std");
const base = @import("base");
const eval = @import("eval");
const roc_target = @import("roc_target");
const CoreCtx = @import("ctx").CoreCtx;
const CacheManager = @import("../cache_manager.zig").CacheManager;

const compile_build = @import("../compile_build.zig");
const compile_package = @import("../compile_package.zig");
const BuildEnv = compile_build.BuildEnv;

const BuildTestError = compile_build.InitError ||
    compile_build.BuildRootError ||
    std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    error{ TestUnexpectedResult, TestExpectedEqual };

/// The modules both packages hold byte for byte: a value-form root (`table`),
/// a value-form root reading an imported constant (`copy`), and an evaluated
/// constant reading that same imported constant (`computed`).
const shared_modules = [_]struct { name: []const u8, source: []const u8 }{
    .{
        .name = "Tables.roc",
        .source =
        \\Tables := [].{
        \\    table : List(U8)
        \\    table = [1, 2, 3]
        \\}
        \\
        ,
    },
    .{
        .name = "Reader.roc",
        .source =
        \\import Tables
        \\
        \\Reader := [].{
        \\    copy : List(U8)
        \\    copy = Tables.table
        \\
        \\    computed : List(U8)
        \\    computed = List.concat(Tables.table, [4])
        \\}
        \\
        ,
    },
};

/// Build an app that imports `first` and then `second`, each the one module
/// its package does not share with the other.
fn buildImporting(
    comptime first: []const u8,
    comptime second: []const u8,
    mode: compile_package.Mode,
    threads: usize,
    strategy: base.SpecializationStrategy,
) BuildTestError!void {
    const io = std.testing.io;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    inline for (.{ "one", "two" }) |package| {
        try tmp_dir.dir.createDirPath(io, "app/" ++ package);
        inline for (shared_modules) |module| {
            try tmp_dir.dir.writeFile(io, .{ .sub_path = "app/" ++ package ++ "/" ++ module.name, .data = module.source });
        }
        try tmp_dir.dir.writeFile(io, .{ .sub_path = "app/" ++ package ++ "/main.roc", .data = "package [Own] {}\n" });
        try tmp_dir.dir.writeFile(io, .{
            .sub_path = "app/" ++ package ++ "/Own.roc",
            .data = "import Reader\n\nOwn := [].{\n    " ++ package ++ " : List(U8)\n    " ++ package ++ " = Reader.copy\n\n    " ++ package ++ "_computed : List(U8)\n    " ++ package ++ "_computed = Reader.computed\n}\n",
        });
    }

    try tmp_dir.dir.createDirPath(io, "app/pf");
    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "app/pf/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try(_, [Exit(I8), ..]) }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args|
        \\    match main!(args) {
        \\        Ok(_) => 0
        \\        Err(Exit(code)) => code
        \\        Err(_) => 1
        \\    }
        \\
        ,
    });
    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "app/main.roc",
        .data = "app [main!] { pf: platform \"./pf/main.roc\", one: \"./one/main.roc\", two: \"./two/main.roc\" }\n\n" ++
            "import " ++ first ++ ".Own as First\n" ++
            "import " ++ second ++ ".Own as Second\n\n" ++
            "main! = |_args| Ok(List.len(List.concat(First." ++ first ++ ", Second." ++ second ++ ")) + List.len(List.concat(First." ++ first ++ "_computed, Second." ++ second ++ "_computed)))\n",
    });

    try checkSharedModules(tmp_dir.dir, .{ "one", "two" }, mode, threads, strategy);
}

fn checkSharedModules(
    dir: std.Io.Dir,
    // A null shorthand names the app itself.
    packages: [2]?[]const u8,
    mode: compile_package.Mode,
    threads: usize,
    strategy: base.SpecializationStrategy,
) BuildTestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    const app_main = try dir.realPathFileAlloc(io, "app/main.roc", gpa);
    defer gpa.free(app_main);
    const cwd = try dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);

    var build_env = try BuildEnv.init(gpa, mode, threads, roc_target.RocTarget.detectNative(), cwd, io, strategy);
    defer build_env.deinit();

    try build_env.build(app_main);

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);
    for (drained) |mod| {
        try std.testing.expectEqual(@as(usize, 0), mod.reports.len);
    }
    try std.testing.expect(build_env.executable_artifacts_finalized);

    // Check the fixture really produced two stores for each checked identity,
    // and both are complete, not just the one selected for lowering.
    const coord = build_env.coordinator orelse return error.TestUnexpectedResult;
    const root_pkg_name = build_env.discovered_pkg_name orelse return error.TestUnexpectedResult;
    const root_pkg = build_env.packages.getPtr(root_pkg_name) orelse return error.TestUnexpectedResult;
    var names: [2][]const u8 = undefined;
    for (packages, &names) |shorthand, *name| {
        name.* = if (shorthand) |s| (root_pkg.shorthands.get(s) orelse return error.TestUnexpectedResult).name else root_pkg_name;
    }
    if (std.mem.lessThan(u8, names[1], names[0])) std.mem.swap([]const u8, &names[0], &names[1]);
    const first = coord.packages.get(names[0]) orelse return error.TestUnexpectedResult;
    const second = coord.packages.get(names[1]) orelse return error.TestUnexpectedResult;
    for ([_][]const u8{ "Tables", "Reader" }) |shared_name| {
        const left = build_env.findModuleByNameInPackage(first, shared_name) orelse return error.TestUnexpectedResult;
        const right = build_env.findModuleByNameInPackage(second, shared_name) orelse return error.TestUnexpectedResult;
        const a = left.checkedArtifact() orelse return error.TestUnexpectedResult;
        const b = right.checkedArtifact() orelse return error.TestUnexpectedResult;
        try std.testing.expect(a != b and a.key.eql(b.key));
        try std.testing.expect(!a.hasUnevaluatedRequests(strategy));
        try std.testing.expect(!b.hasUnevaluatedRequests(strategy));
        try std.testing.expectEqual(a, coord.checkedArtifactByKey(a.key.digest()).?);
    }
}

// Both import orders and both specialization strategies (`.lss` and `.boxy`,
// which `roc check` and dev builds use) are covered.

test "issue 13662: constants read across byte-identical modules of two packages, first package imported first" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try buildImporting("one", "two", .single_threaded, 1, strategy);
    }
}

test "issue 13662: constants read across byte-identical modules of two packages, second package imported first" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try buildImporting("two", "one", .single_threaded, 1, strategy);
    }
}

test "issue 13662: constants read across byte-identical modules under multi-threaded boxy check" {
    try buildImporting("two", "one", .multi_threaded, 2, .boxy);
}

test "issue 13662: an app and platform import the same files from their shared directory" {
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(io, "app");
    inline for (shared_modules) |module| {
        try tmp.dir.writeFile(io, .{ .sub_path = "app/" ++ module.name, .data = module.source });
    }
    try tmp.dir.writeFile(io, .{
        .sub_path = "app/main.roc",
        .data =
        \\app [main] { pf: platform "./platform.roc" }
        \\import Reader
        \\main : U64 -> U64
        \\main = |n| n + List.len(Reader.copy)
        ,
    });
    try tmp.dir.writeFile(io, .{
        .sub_path = "app/platform.roc",
        .data =
        \\platform ""
        \\    requires { main : U64 -> U64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host }
        \\import Reader
        \\main_for_host : U64 -> U64
        \\main_for_host = |n| main(n) + List.len(Reader.computed)
        ,
    });
    try checkSharedModules(tmp.dir, .{ null, "pf" }, .multi_threaded, 2, .boxy);
}

test "issue 13662: shared roots report once across logical paths, early evaluation and cache replay" {
    const io = std.testing.io;
    const gpa = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const folders = .{ "Left", "Middle", "Right" };
    inline for (folders) |folder| {
        try tmp.dir.createDirPath(io, folder);
        try tmp.dir.writeFile(io, .{ .sub_path = folder ++ "/Tables.roc", .data = shared_modules[0].source });
        try tmp.dir.writeFile(io, .{ .sub_path = folder ++ "/Reader.roc", .data =
            \\import Tables
            \\Reader := [].{
            \\    computed : List(U8)
            \\    computed = {
            \\        dbg 1.U8
            \\        dbg 1.U8
            \\        dbg 2.U8
            \\        List.concat(Tables.table, [4])
            \\    }
            \\}
        });
    }
    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data =
        \\app [main] { pf: platform "./platform.roc" }
        \\import Right/Reader as R
        \\import Middle/Reader as M
        \\import Left/Reader as L
        \\main : U64 -> U64
        \\main = |n| n + List.len(R.computed) + List.len(M.computed) + List.len(L.computed)
    });
    try tmp.dir.writeFile(io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires { main : U64 -> U64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host }
        \\main_for_host : U64 -> U64
        \\main_for_host = |n| main(n)
    });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(path);
    const Capture = struct {
        bytes: std.ArrayList(u8) = .empty,
        fn write(raw: ?*anyopaque, _: std.Io, bytes: []const u8) CoreCtx.StdioError!void {
            const self: *@This() = @ptrCast(@alignCast(raw.?));
            self.bytes.appendSlice(std.testing.allocator, bytes) catch return error.IoError;
        }
    };
    const Cache = enum { disabled, cold, warm };
    const target = roc_target.RocTarget.detectNative();
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        const cache_dir = try std.fs.path.join(gpa, &.{ cwd, @tagName(strategy) });
        defer gpa.free(cache_dir);
        for ([_]Cache{ .disabled, .cold, .warm }) |cache| {
            var capture = Capture{};
            defer capture.bytes.deinit(gpa);
            var build = try BuildEnv.init(gpa, .multi_threaded, 2, target, cwd, io, strategy);
            defer build.deinit();
            build.filesystem.ctx = &capture;
            build.filesystem.vtable.writeStderr = Capture.write;
            if (cache != .disabled) {
                const manager = try gpa.create(CacheManager);
                manager.* = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = cache_dir }, build.filesystem);
                build.setCacheManager(manager);
                if (strategy == .boxy) build.boxy_object_lowering = .{
                    .target = target,
                    .config = .{
                        .specialization_strategy = .boxy,
                        .erased_capture_prefix = @import("builtins").erased_callable.hot_reload_capture_prefix_size,
                        .owned_proc_signatures = true,
                    },
                    .opt = "dev",
                    .inline_expects = false,
                };
            }
            build.defer_post_check = true;
            try build.build(path);
            const coord = build.coordinator.?;
            try std.testing.expect(!coord.hasUserErrors());
            const pkg = coord.packages.get(build.discovered_pkg_name.?).?;
            if (strategy == .boxy and cache == .cold and !eval.CompileTimeFinalization.compilerHostMustUseInterpreterForCtfe()) {
                // Early evaluation writes eligible value-form roots immediately.
                // The shared Tables must instead wait for program finalization.
                try std.testing.expect(coord.early_evaluation != null);
                inline for (folders) |folder| {
                    const tables = build.findModuleByNameInPackage(pkg, folder ++ "/Tables").?;
                    try std.testing.expect(tables.checkedArtifact().?.hasUnevaluatedRequests(.boxy));
                }
            }
            try build.finishCheckedProgram();
            const drained = try build.drainReports();
            defer build.freeDrainedReports(drained);
            for (drained) |mod| try std.testing.expectEqual(@as(usize, 0), mod.reports.len);
            try std.testing.expectEqualStrings("[dbg] 1\n[dbg] 1\n[dbg] 2\n", capture.bytes.items);
            const owner = build.findModuleByNameInPackage(pkg, "Left/Reader").?.checkedArtifact().?;
            try std.testing.expectEqual(owner, coord.checkedArtifactByKey(owner.key.digest()).?);
            inline for (folders) |folder| {
                const module = build.findModuleByNameInPackage(pkg, folder ++ "/Reader").?;
                const artifact = module.checkedArtifact().?;
                try std.testing.expect(artifact.key.eql(owner.key));
                try std.testing.expect(!artifact.hasUnevaluatedRequests(strategy));
                try std.testing.expectEqual(cache == .warm, artifact.serialized_backing != null);
                try std.testing.expectEqual(@as(usize, 3), artifact.compile_time_debug.entries.items().len);
            }
        }
    }
}
