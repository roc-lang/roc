//! Issue 13662 (and 13606): two packages that hold byte-identical modules
//! give those modules one checked identity and an artifact each. A constant
//! that reads a constant of such a module must find it complete in whichever
//! of the artifacts it is read from.

const std = @import("std");
const base = @import("base");
const roc_target = @import("roc_target");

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
    const gpa = std.testing.allocator;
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

    const app_main = try tmp_dir.dir.realPathFileAlloc(io, "app/main.roc", gpa);
    defer gpa.free(app_main);
    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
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

    // Regardless of import order or worker scheduling, `checked_artifact_index`
    // maps each shared checked identity to the lowest-ordered package ("one").
    const coord = build_env.coordinator orelse return error.TestUnexpectedResult;
    const root_pkg_name = build_env.discovered_pkg_name orelse return error.TestUnexpectedResult;
    const root_pkg = build_env.packages.getPtr(root_pkg_name) orelse return error.TestUnexpectedResult;
    const one_pkg_name = (root_pkg.shorthands.get("one") orelse return error.TestUnexpectedResult).name;
    const one_coord_pkg = coord.packages.get(one_pkg_name) orelse return error.TestUnexpectedResult;
    for ([_][]const u8{ "Tables", "Reader" }) |shared_name| {
        const mod_id = one_coord_pkg.module_names.get(shared_name) orelse return error.TestUnexpectedResult;
        const mod = one_coord_pkg.getModule(mod_id) orelse return error.TestUnexpectedResult;
        const artifact = mod.checkedArtifact() orelse return error.TestUnexpectedResult;
        const indexed = coord.checked_artifact_index.get(artifact.key.bytes) orelse return error.TestUnexpectedResult;
        try std.testing.expectEqualStrings(one_pkg_name, indexed.pkg.name);
        try std.testing.expectEqual(mod_id, indexed.module_id);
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
