//! Regression test for https://github.com/roc-lang/roc/issues/13837.
//!
//! The platform's `start` and the app's `main` both read the polymorphic
//! constant `Items.empty` at the same closed type, and the platform module
//! `Count` makes the platform's compile-time evaluation run before the app's.
//! Whatever order the modules' keys sort in, the program checks cleanly and
//! lowers under both specialization strategies. The key order follows every
//! module's bytes, so the test lowers the files as given and with each of 40
//! trailing comments appended to every file.
const std = @import("std");
const harness = @import("lower_to_lir_harness.zig");

const app_source =
    \\app [main] { pf: platform "./platform/main.roc" }
    \\
    \\import pf.Items
    \\
    \\main : Str -> Str
    \\main = |t| t.concat(Items.empty.len().to_str())
    \\
;

const platform_source =
    \\platform ""
    \\    requires {} { main : Str -> Str }
    \\    exposes [Items]
    \\    packages {}
    \\    provides { "app_main": main_for_host }
    \\    targets: { x64glibc: { inputs: [app] } }
    \\
    \\import Count
    \\import Items
    \\
    \\start = { count: 0.U64, items: Items.empty }
    \\
    \\main_for_host : Str -> Str
    \\main_for_host = |t| main(t).concat((start.count + Count.one).to_str())
    \\
;

const count_source =
    \\Count :: [].{
    \\    one : U64
    \\    one = 1
    \\}
    \\
;

const items_source =
    \\Items :: [].{
    \\    empty = []
    \\}
    \\
;

fn writeWithSuffix(io: std.Io, dir: std.Io.Dir, sub_path: []const u8, source: []const u8, suffix: []const u8) harness.LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const data = try std.mem.concat(gpa, u8, &.{ source, suffix });
    defer gpa.free(data);
    try dir.writeFile(io, .{ .sub_path = sub_path, .data = data });
}

fn expectVariantLowers(suffix: []const u8) harness.LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDirPath(io, "platform");
    try writeWithSuffix(io, tmp.dir, "app.roc", app_source, suffix);
    try writeWithSuffix(io, tmp.dir, "platform/main.roc", platform_source, suffix);
    try writeWithSuffix(io, tmp.dir, "platform/Count.roc", count_source, suffix);
    try writeWithSuffix(io, tmp.dir, "platform/Items.roc", items_source, suffix);

    const app_path = try tmp.dir.realPathFileAlloc(io, "app.roc", gpa);
    defer gpa.free(app_path);

    try harness.expectAppPathLowersToMonotype(app_path);
    try harness.expectAppPathLowersToLirWithOptions(app_path, .{ .specialization_strategy = .boxy });
}

test "issue 13837: a polymorphic constant read by the platform and the app lowers in every module key order" {
    try expectVariantLowers("");

    var n: usize = 1;
    while (n <= 40) : (n += 1) {
        var buf: [16]u8 = undefined;
        const suffix = try std.fmt.bufPrint(&buf, "# {d}\n", .{n});
        try expectVariantLowers(suffix);
    }
}
