//! The platform's use of an annotated app definition is one use of its scheme
//! (design.md "Class Comparisons"): each of the scheme's own requirements that
//! the platform's type does not satisfy is one mistake and is reported once.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");

const ReportTestError = compile_build.InitError ||
    compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    error{ TestUnexpectedResult, TestExpectedEqual };

const platform_source =
    \\platform ""
    \\    requires {} { main! : List(Str) => Try({}, [Exit(I32), ..]) }
    \\    exposes []
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\main_for_host! : List(Str) => I32
    \\main_for_host! = |args| match main!(args) {
    \\    Ok({}) => 0
    \\    Err(Exit(code)) => code
    \\    Err(_) => 1
    \\}
;

fn expectMissingMethods(app_source: []const u8, expected: usize) ReportTestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "platform.roc", .data = platform_source });
    try tmp.dir.writeFile(io, .{ .sub_path = "app.roc", .data = app_source });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const app_path = try tmp.dir.realPathFileAlloc(io, "app.roc", gpa);
    defer gpa.free(app_path);

    var build_env = try compile_build.BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build_env.deinit();
    build_env.build(app_path) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => try std.testing.expect(expected != 0),
    };
    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var missing_methods: usize = 0;
    for (drained) |module| {
        for (module.reports) |report| {
            if (report.severity == .warning) continue;
            try std.testing.expectEqualStrings("Missing Method", report.title);
            missing_methods += 1;
        }
    }
    try std.testing.expectEqual(expected, missing_methods);
}

test "a requirement the platform's use of a definition does not satisfy is reported once" {
    try expectMissingMethods(
        \\app [main!] { pf: platform "./platform.roc" }
        \\
        \\describe : Try({}, [Exit(I32), ..e]) -> Str where [e.zap : e -> Str]
        \\describe = |result| match result {
        \\    Ok(_) => "ok"
        \\    Err(_) => "err"
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I32), ..e]) where [e.zap : e -> Str]
        \\main! = |_args| {
        \\    result = Ok({})
        \\    _ = describe(result)
        \\    result
        \\}
    , 1);
}

test "each requirement the platform's use of a definition does not satisfy is reported" {
    try expectMissingMethods(
        \\app [main!] { pf: platform "./platform.roc" }
        \\
        \\main! : List(Str) => Try({}, [Exit(I32), ..e]) where [e.zap : e -> Str, e.zip : e -> Str]
        \\main! = |_args| Ok({})
    , 2);
}

test "a definition without requirements satisfies the platform at its own row" {
    try expectMissingMethods(
        \\app [main!] { pf: platform "./platform.roc" }
        \\
        \\main! : List(Str) => Try({}, [Exit(I32), ..e])
        \\main! = |_args| Ok({})
    , 0);
}
