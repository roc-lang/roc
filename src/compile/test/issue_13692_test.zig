//! Regression tests for https://github.com/roc-lang/roc/issues/13692.
//!
//! An app-provided procedure whose codec requirement is on a type variable
//! (a `Json.parse` wrapper) can only be compiled at an instantiation. A
//! successful platform requirement on it is the only thing that supplies one,
//! so without it the procedure is not a root: a default app whose `main!`
//! returns such a wrapper reports its type errors, and an app that provides an
//! unused wrapper checks and lowers.
const std = @import("std");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const app_source =
    \\main! = |_args| parse
    \\parse : Str -> Try(a, [ParseError]) where [a.parser_for : []
    \\parse = |str| Json.parse(str)
    \\
;

test "issue 13692: default app with a malformed where clause on a Json.parse wrapper reports errors" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data = app_source });

    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(main_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build_env.deinit();

    build_env.build(main_path) catch {};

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

    try std.testing.expect(errors > 0);
}

test "issue 13692: an app that provides an unused Json.parse wrapper lowers" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "app.roc", .data =
        \\app [main!, parse] { pf: platform "./platform.roc" }
        \\main! = |_args| Ok({})
        \\parse = |str| Json.parse(str)
    });
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args| match main!(args) {
        \\    Ok({}) => 0
        \\    Err(Exit(code)) => code
        \\    Err(_) => 1
        \\}
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(io, "app.roc", gpa);
    defer gpa.free(app_path);
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.expectAppPathLowersToLirWithOptions(app_path, .{ .specialization_strategy = strategy });
    }
}
