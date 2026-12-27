//! Regression test for https://github.com/roc-lang/roc/issues/13580.
//!
//! `check = |{}| Q.ready(view)` depends on nothing at runtime, but the
//! generated `Json.Parseable` requirement of `view`'s record type is published
//! on `check`'s scheme, so its evidence is a parameter each use of `check`
//! supplies. The program checks without errors under Boxy compile-time
//! evaluation (the default for `roc check`), which needs `Q.ready(view)` to
//! stay in `check`'s body instead of becoming a caller-less compile-time root.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const q_source =
    \\Q :: {}.{
    \\    row.Readable : where [row.Json.Parseable([InvalidJson(Str)])]
    \\    Prepared(out) :: { text : Str }.{
    \\        text : Q.Prepared(out) -> Str
    \\        text = |Prepared.(p)| p.text
    \\    }
    \\    ready : (row -> out) -> Q.Prepared(out) where [out.Q.Readable]
    \\    ready = |_f| Prepared.({ text: "rows" })
    \\}
    \\
;

const main_source =
    \\import Q
    \\View : { kind : [Admin, Member] }
    \\view : View -> View
    \\view = |m| m
    \\check = |{}| Q.ready(view)
    \\shown : Q.Prepared(out) -> Str
    \\shown = |p| p.text()
    \\case : Str -> { name : Str, check : Str }
    \\case = |name| { name, check: shown(check({})) }
    \\main! = |_args| {
    \\    echo!("${case("a").check}\n")
    \\    Ok({})
    \\}
    \\
;

test "issue 13580: compile-time root reaching a Json.Parseable requirement published on its caller checks under Boxy" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{ .sub_path = "Q.roc", .data = q_source });
    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data = main_source });

    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp.dir.realPathFileAlloc(io, "main.roc", gpa);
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
