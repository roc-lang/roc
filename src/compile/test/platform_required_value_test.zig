//! A value a platform requires has one type throughout the application, even
//! when its definition is a bare alias of a polymorphic binding (design.md
//! "Platform-Required Values").
//! repro for https://github.com/roc-lang/roc/issues/13619

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const harness = @import("lower_to_lir_harness.zig");
const BuildEnv = compile_build.BuildEnv;

const FixtureError = compile_build.InitError ||
    compile_build.BuildRootError ||
    std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    error{ TestUnexpectedResult, TestExpectedEqual };

const platform_main =
    \\platform ""
    \\    requires { [State : state] for main : Program(state) }
    \\    exposes [Program]
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\    hosted {}
    \\
    \\import Program
    \\
    \\main_for_host! : {} => U64
    \\main_for_host! = |_| Program.run(main)
    \\
;

const platform_program =
    \\Program(state) :: { start : () -> state, view : state -> U64 }.{
    \\    make : (() -> state), (state -> U64) -> Program(state)
    \\    make = |start, view| { start, view }
    \\
    \\    run : Program(state) -> U64
    \\    run = |p| (p.view)((p.start)())
    \\}
    \\
;

/// `program`'s type keeps the open tag union `[Rows, ..]`, so it is a
/// polymorphic constant.
const mod_source =
    \\import pf.Program
    \\
    \\Mod := [Rows].{
    \\    program : Program(_)
    \\    program = Program.make(|| Rows, |_| 1)
    \\}
    \\
;

const Fixture = struct {
    tmp_dir: std.testing.TmpDir,
    app_path: [:0]u8,
    cwd: [:0]u8,

    fn init(app: []const u8) FixtureError!Fixture {
        const gpa = std.testing.allocator;
        const io = std.testing.io;
        var tmp_dir = std.testing.tmpDir(.{});
        errdefer tmp_dir.cleanup();
        try tmp_dir.dir.createDirPath(io, "platform");
        try tmp_dir.dir.writeFile(io, .{ .sub_path = "platform/main.roc", .data = platform_main });
        try tmp_dir.dir.writeFile(io, .{ .sub_path = "platform/Program.roc", .data = platform_program });
        try tmp_dir.dir.writeFile(io, .{ .sub_path = "Mod.roc", .data = mod_source });
        try tmp_dir.dir.writeFile(io, .{ .sub_path = "app.roc", .data = app });
        const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
        errdefer gpa.free(cwd);
        const app_path = try tmp_dir.dir.realPathFileAlloc(io, "app.roc", gpa);
        return .{ .tmp_dir = tmp_dir, .app_path = app_path, .cwd = cwd };
    }

    fn deinit(self: *Fixture) void {
        std.testing.allocator.free(self.app_path);
        std.testing.allocator.free(self.cwd);
        self.tmp_dir.cleanup();
    }

    /// The titles of every report checking the app produces.
    fn reportTitles(self: *Fixture, titles: *std.ArrayList([]const u8)) FixtureError!void {
        const gpa = std.testing.allocator;
        var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), self.cwd, std.testing.io, .boxy);
        defer build_env.deinit();
        try build_env.build(self.app_path);
        const drained = try build_env.drainReports();
        defer build_env.freeDrainedReports(drained);
        for (drained) |module_reports| {
            for (module_reports.reports) |report| try titles.append(gpa, try gpa.dupe(u8, report.title));
        }
    }
};

fn expectReports(app: []const u8, expected: []const []const u8) FixtureError!void {
    const gpa = std.testing.allocator;
    var fixture = try Fixture.init(app);
    defer fixture.deinit();
    var titles: std.ArrayList([]const u8) = .empty;
    defer {
        for (titles.items) |title| gpa.free(title);
        titles.deinit(gpa);
    }
    try fixture.reportTitles(&titles);
    if (expected.len != titles.items.len) for (titles.items) |title| std.debug.print("report: {s}\n", .{title});
    try std.testing.expectEqual(expected.len, titles.items.len);
    for (expected, titles.items) |want, got| try std.testing.expectEqualStrings(want, got);
}

test "platform-required value: a bare alias of a polymorphic constant checks and lowers" {
    const app =
        \\app [main] { pf: platform "./platform/main.roc" }
        \\
        \\import pf.Program
        \\import Mod
        \\
        \\main : Program(_)
        \\main = Mod.program
        \\
    ;
    try expectReports(app, &.{});
    var fixture = try Fixture.init(app);
    defer fixture.deinit();
    try harness.expectAppPathLowersToLirWithOptions(fixture.app_path, .{ .specialization_strategy = .boxy });
    try harness.expectAppPathLowersToLirWithOptions(fixture.app_path, .{ .specialization_strategy = .lss });
}

test "platform-required value: uses of the alias at two incompatible types conflict" {
    try expectReports(
        \\app [main] { pf: platform "./platform/main.roc" }
        \\
        \\import pf.Program
        \\import Mod
        \\
        \\main : Program(_)
        \\main = Mod.program
        \\
        \\narrow : Program([Rows])
        \\narrow = main
        \\
        \\wide : Program([Rows, Cols])
        \\wide = main
        \\
    , &.{"Type Mismatch"});
}

test "platform-required value: the aliased constant stays polymorphic" {
    try expectReports(
        \\app [main] { pf: platform "./platform/main.roc" }
        \\
        \\import pf.Program
        \\import Mod
        \\
        \\main : Program(_)
        \\main = Mod.program
        \\
        \\narrow : Program([Rows])
        \\narrow = Mod.program
        \\
        \\wide : Program([Rows, Cols])
        \\wide = Mod.program
        \\
    , &.{});
}

test "platform-required value: an annotation introducing a type variable is rejected" {
    try expectReports(
        \\app [main] { pf: platform "./platform/main.roc" }
        \\
        \\import pf.Program
        \\import Mod
        \\
        \\main : Program([Rows, ..])
        \\main = Mod.program
        \\
    , &.{"Value Is Not Polymorphic"});
}
