//! Regression test for https://github.com/roc-lang/roc/issues/13837.
//!
//! The platform's `start` and the app's `main` both read the polymorphic
//! constant `Items.empty` at the same closed type, and the platform module
//! `Count` makes the platform's compile-time evaluation run before the app's.
//! Whatever order the modules' keys sort in, the program checks cleanly and
//! lowers under both specialization strategies. The key order follows every
//! module's bytes, so each test lowers the files as given and with each of 40
//! trailing comments appended to every file.
//!
//! The constant is computed only by its own instances' evaluations, so a `dbg`
//! in its body is reported once, by its canonical instance (design.md
//! "Polymorphic Constants").
const std = @import("std");
const base = @import("base");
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

const items_with_dbg_source =
    \\Items :: [].{
    \\    empty = {
    \\        dbg "building empty"
    \\        []
    \\    }
    \\}
    \\
;

/// The files as given, then with each of 40 trailing comments.
const variant_count = 41;

fn writeWithSuffix(io: std.Io, dir: std.Io.Dir, sub_path: []const u8, source: []const u8, suffix: []const u8) harness.LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const data = try std.mem.concat(gpa, u8, &.{ source, suffix });
    defer gpa.free(data);
    try dir.writeFile(io, .{ .sub_path = sub_path, .data = data });
}

/// Write variant `n` of the program, with `items` as its `Items` module, into
/// `dir`, and return the app's path, which the caller frees.
fn writeVariant(dir: std.Io.Dir, items: []const u8, n: usize) harness.LowerToLirHarnessError![:0]u8 {
    const io = std.testing.io;
    var buf: [16]u8 = undefined;
    const suffix = if (n == 0) "" else try std.fmt.bufPrint(&buf, "# {d}\n", .{n});

    try dir.createDirPath(io, "platform");
    try writeWithSuffix(io, dir, "app.roc", app_source, suffix);
    try writeWithSuffix(io, dir, "platform/main.roc", platform_source, suffix);
    try writeWithSuffix(io, dir, "platform/Count.roc", count_source, suffix);
    try writeWithSuffix(io, dir, "platform/Items.roc", items, suffix);
    return try dir.realPathFileAlloc(io, "app.roc", std.testing.allocator);
}

test "issue 13837: a polymorphic constant read by the platform and the app lowers in every module key order" {
    for (0..variant_count) |n| {
        var tmp = std.testing.tmpDir(.{});
        defer tmp.cleanup();
        const app_path = try writeVariant(tmp.dir, items_source, n);
        defer std.testing.allocator.free(app_path);

        try harness.expectAppPathLowersToMonotype(app_path);
        try harness.expectAppPathLowersToLirWithOptions(app_path, .{ .specialization_strategy = .boxy });
    }
}

test "issue 13837: a polymorphic constant read by the platform and the app reports its dbg once in every module key order" {
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        for (0..variant_count) |n| {
            var tmp = std.testing.tmpDir(.{});
            defer tmp.cleanup();
            const app_path = try writeVariant(tmp.dir, items_with_dbg_source, n);
            defer std.testing.allocator.free(app_path);

            var stderr: std.Io.Writer.Allocating = .init(std.testing.allocator);
            defer stderr.deinit();
            try harness.expectAppPathLowersToLirWithOptions(app_path, .{
                .specialization_strategy = strategy,
                .stderr_out = &stderr,
            });
            try std.testing.expectEqualStrings("[dbg] \"building empty\"\n", stderr.written());
        }
    }
}
