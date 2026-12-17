//! Regression test for issue #13688.

const std = @import("std");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

test "issue 13688: unannotated required value calling a function from a polymorphic record constant lowers" {
    // Repro for https://github.com/roc-lang/roc/issues/13688.
    // `init!` is unannotated and returns `[]`, so `Model` is bound only through
    // the platform's `for init!` clause. The unannotated required value `view`
    // calls a function it reads out of the polymorphic top-level record
    // constant `lens`. The app must lower to LIR under both specialization
    // strategies; Boxy lowering instead panics because an edge from
    // `render_for_host!` supplies no literal arguments for its callee's
    // literal requirement.
    const gpa = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, "platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [Model, init!, view] { pf: platform "./platform/main.roc" }
        \\
        \\Model : List(U8)
        \\
        \\init! = |_| []
        \\
        \\lens = { get: |x| x }
        \\
        \\view = { f: |m| {
        \\    _ = (lens.get)(m)
        \\    "1"
        \\} }
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "platform/main.roc",
        .data =
        \\platform ""
        \\    requires {
        \\        [Model : model] for init! : Str => model,
        \\        view : { f : Model -> Str }
        \\    }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_render": render_for_host! }
        \\
        \\render_for_host! : Str => Str
        \\render_for_host! = |flags| (view.f)(init!(flags))
        ,
    });

    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.expectAppPathLowersToLirWithOptions(app_path, .{ .specialization_strategy = strategy, .target_usize = .u32 });
    }
}
