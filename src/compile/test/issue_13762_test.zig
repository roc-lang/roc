//! Regression tests for https://github.com/roc-lang/roc/issues/13762: a
//! top-level record destructure that repeats a field binds nothing through the
//! duplicate field, so a lookup of a name only the duplicate's sub-pattern
//! would bind reports that nothing has that name, whether it comes before or
//! after the destructure, and checking finishes. The same holds for the other
//! names a rejected part of a destructure would bind: a list rest after its
//! list's first, a rest outside a list, and an `as` over a malformed pattern.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const CheckModuleError = compile_build.InitError ||
    compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError;

const ReportCounts = struct {
    duplicate_field: usize = 0,
    name_not_in_scope: usize = 0,
    other_errors: usize = 0,
};

fn checkModuleReports(source: []const u8) CheckModuleError!ReportCounts {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data = source });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp_dir.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(module_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build_env.deinit();
    try build_env.build(module_path);

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var counts = ReportCounts{};
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.mem.eql(u8, report.title, "Duplicate Record Field")) {
                counts.duplicate_field += 1;
            } else if (std.mem.eql(u8, report.title, "Name Not In Scope")) {
                counts.name_not_in_scope += 1;
            } else if (report.severity != .warning) {
                counts.other_errors += 1;
            }
        }
    }
    return counts;
}

test "issue 13762: a lookup after a top-level destructure of the duplicate field's binder is not in scope" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\{ a, a: b } = { a: 1 }
        \\x = b
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .duplicate_field = 1, .name_not_in_scope = 1 }, counts);
}

test "issue 13762: a lookup ahead of a top-level destructure of the duplicate field's binder is not in scope" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b
        \\{ a, a: b } = { a: 1 }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .duplicate_field = 1, .name_not_in_scope = 1 }, counts);
}

test "issue 13762: a binder nested in a duplicate field of a top-level destructure is not in scope" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b
        \\{ a, a: { c: b } } = { a: { c: 1 } }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .duplicate_field = 1, .name_not_in_scope = 1 }, counts);
}

test "issue 13762: a string pattern's capture in a duplicate field of a top-level destructure is not in scope" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b
        \\{ a, a: "p${b}" } = { a: "pq" }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .duplicate_field = 1, .name_not_in_scope = 1 }, counts);
}

test "issue 13762: the first of two fields with one label keeps its binder" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = a
        \\{ a, a: b } = { a: 1 }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .duplicate_field = 1 }, counts);
}

test "issue 13762: a label repeated in a nested record pattern is no duplicate" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = c + b
        \\{ a: { b: c }, b } = { a: { b: 1 }, b: 2 }
        \\
    );
    try std.testing.expectEqual(ReportCounts{}, counts);
}

test "issue 13762: a named record rest binds its name" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = others
        \\{ a, ..others } = { a: 1, c: 2 }
        \\
    );
    try std.testing.expectEqual(ReportCounts{}, counts);
}

test "issue 13762: a second list rest binds nothing" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b
        \\{ l: [.. as a, .. as b] } = { l: [1] }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .name_not_in_scope = 1, .other_errors = 1 }, counts);
}

test "issue 13762: a list rest after an unnamed one binds nothing" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b
        \\{ l: [.., .. as b] } = { l: [1] }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .name_not_in_scope = 1, .other_errors = 1 }, counts);
}

test "issue 13762: the first of two list rests keeps its binder" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = a
        \\{ l: [.. as a, .. as b] } = { l: [1] }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .other_errors = 1 }, counts);
}

test "issue 13762: a rest outside a list binds nothing" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b
        \\(a, .. as b) = (1, 2)
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .name_not_in_scope = 1, .other_errors = 1 }, counts);
}

test "issue 13762: an `as` over a malformed pattern binds nothing" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b
        \\{ r: { a? } as b } = { r: 1 }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .name_not_in_scope = 1, .other_errors = 2 }, counts);
}

test "issue 13762: an `as` over a malformed pattern in parentheses binds nothing" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b
        \\{ r: (({ a? })) as b } = { r: 1 }
        \\
    );
    try std.testing.expectEqual(ReportCounts{ .name_not_in_scope = 1, .other_errors = 2 }, counts);
}

test "issue 13762: an `as` over a pattern in parentheses binds its name" {
    const counts = try checkModuleReports(
        \\module [x]
        \\
        \\x = b + c
        \\{ r: (c) as b } = { r: 1 }
        \\
    );
    try std.testing.expectEqual(ReportCounts{}, counts);
}
