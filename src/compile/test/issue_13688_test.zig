//! A platform's read of an unannotated required value whose body reads a
//! polymorphic constant at a type naming a variable from another app binding.

const std = @import("std");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

test "issue 13688: unannotated required value calling a function from a polymorphic record constant lowers" {
    // `init!` is unannotated and returns `[]`, so `Model` is bound only through
    // the platform's `for init!` clause and `view`'s type still names the list's
    // element variable. The unannotated required value `view` calls a function
    // it reads out of the polymorphic top-level record constant `lens`, so
    // `view`'s entry wrapper has a literal requirement for `lens`'s instance,
    // which the platform's read of `view` supplies.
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

const RequiredValueAppError = harness.LowerToLirHarnessError ||
    std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError;

fn expectRequiredValueAppLowers(app: []const u8, platform: []const u8, view_module: ?[]const u8) RequiredValueAppError!void {
    const gpa = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, "platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "main.roc", .data = app });
    try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "platform/main.roc", .data = platform });
    if (view_module) |source| try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "platform/View.roc", .data = source });

    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        try harness.expectAppPathLowersToLirWithOptions(app_path, .{ .specialization_strategy = strategy, .target_usize = .u32 });
    }
}

test "issue 13688: required value reading a record-of-closures constant at a record of rows lowers" {
    try expectRequiredValueAppLowers(
        \\app [Model, init!, view] { pf: platform "./platform/main.roc" }
        \\
        \\import pf.View
        \\
        \\Row : { id : Str }
        \\
        \\Model : { rows : List(Row) }
        \\
        \\init! = |_| { rows: [] }
        \\
        \\rows_lens = { get: |m| m.rows }
        \\
        \\view = View.text_of(|m| (rows_lens.get)(m).len().to_str())
    ,
        \\platform ""
        \\    requires {
        \\        [Model : model] for init! : Str => model,
        \\        view : View(Model)
        \\    }
        \\    exposes [View]
        \\    packages {}
        \\    provides { "roc_render": render_for_host! }
        \\
        \\import View
        \\
        \\render_for_host! : Str => Str
        \\render_for_host! = |flags| View.render(view, init!(flags))
    ,
        \\View(s) := [
        \\    Text(Str),
        \\    TextOf((s -> Str)),
        \\].{
        \\    text_of : (s -> Str) -> View(s)
        \\    text_of = |f| TextOf(f)
        \\
        \\    render : View(s), s -> Str
        \\    render = |node, s|
        \\        match node {
        \\            Text(t) => t
        \\            TextOf(f) => f(s)
        \\        }
        \\}
    );
}

test "issue 13688: required value whose closure inspects the model lowers" {
    try expectRequiredValueAppLowers(
        \\app [Model, init!, view] { pf: platform "./platform/main.roc" }
        \\
        \\Model : List(U8)
        \\
        \\init! = |_| []
        \\
        \\lens = { get: |x| x }
        \\
        \\view = { f: |m| Str.inspect((lens.get)(m)) }
    ,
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
    , null);
}
