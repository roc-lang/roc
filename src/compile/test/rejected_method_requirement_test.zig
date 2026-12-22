//! Rejected method requirements retire the code that needs the method.
//!
//! A where clause can only require methods, so a requirement whose type is not
//! a function is rejected where it is written. The annotation stating it then
//! declares no type, so nothing in the annotated body is checked against the
//! requirement or lowered through it. A literal pattern compares through its
//! type's `is_eq`, so an `is_eq` of the wrong type rejects the pattern.
const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

/// Every error the setup of a checked build can return.
const BuildError = std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    compile_build.InitError ||
    std.mem.Allocator.Error;

/// Check `source` completely and expect exactly the reports in `expected`, in
/// order.
fn expectReports(source: []const u8, expected: []const []const u8) (BuildError || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data = source });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const main_path = try tmp_dir.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(main_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build_env.deinit();

    build_env.build(main_path) catch {};

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var titles: std.ArrayListUnmanaged([]const u8) = .empty;
    defer titles.deinit(gpa);
    for (drained) |module_reports| {
        for (module_reports.reports) |report| try titles.append(gpa, report.title);
    }
    errdefer for (titles.items) |title| std.debug.print("reported: {s}\n", .{title});
    try std.testing.expectEqual(expected.len, titles.items.len);
    for (expected, titles.items) |want, got| try std.testing.expectEqualStrings(want, got);
}

test "a where requirement that is a type variable is rejected when a literal pattern would compare with it" {
    try expectReports(
        \\Repro := {}.{
        \\    rank : a -> U64 where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]), a.is_eq : a]
        \\    rank = |value| match value {
        \\        "low" => 1
        \\        _ => 2
        \\    }
        \\}
        \\
    , &.{"Where Requirement Not A Function"});
}

test "a where requirement that is a concrete non-function type is rejected when a literal pattern would compare with it" {
    try expectReports(
        \\Repro := {}.{
        \\    rank : a -> U64 where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]), a.is_eq : (a, Bool)]
        \\    rank = |value| match value {
        \\        "low" => 1
        \\        _ => 2
        \\    }
        \\}
        \\
    , &.{"Where Requirement Not A Function"});
}

test "a where alias stating a requirement that is not a function is rejected once, at the alias" {
    try expectReports(
        \\a.Low : where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]), a.is_eq : Bool]
        \\
        \\Repro := {}.{
        \\    rank : a -> U64 where [a.Low]
        \\    rank = |value| match value {
        \\        "low" => 1
        \\        _ => 2
        \\    }
        \\
        \\    second : a -> U64 where [a.Low]
        \\    second = |value| match value {
        \\        "high" => 1
        \\        _ => 2
        \\    }
        \\}
        \\
    , &.{"Where Requirement Not A Function"});
}

test "a use of a method whose where requirement is not a function adds no second report" {
    try expectReports(
        \\Repro := {}.{
        \\    add : a -> a where [a.plus : a]
        \\    add = |v| v + v
        \\}
        \\
    , &.{"Where Requirement Not A Function"});
}

test "a where requirement for is_eq with too few arguments rejects a literal pattern" {
    try expectReports(
        \\Repro := {}.{
        \\    rank : a -> U64 where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]), a.is_eq : a -> Bool]
        \\    rank = |value| match value {
        \\        "low" => 1
        \\        _ => 2
        \\    }
        \\}
        \\
    , &.{"Type Mismatch"});
}

test "a nominal type whose is_eq returns a non-Bool rejects a numeral pattern" {
    try expectReports(
        \\Repro := { t : I64 }.{
        \\    from_numeral : Numeral -> Try(Repro, [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok({ t: 1 })
        \\
        \\    is_eq : Repro, Repro -> Str
        \\    is_eq = |_, _| "no"
        \\
        \\    rank : Repro -> U64
        \\    rank = |value| match value {
        \\        3 => 1
        \\        _ => 2
        \\    }
        \\}
        \\
    , &.{"Type Mismatch"});
}

test "a nominal type whose is_eq takes another type rejects a string pattern" {
    try expectReports(
        \\Repro := { t : Str }.{
        \\    from_quote : Str -> Try(Repro, [BadQuotedBytes(Str)])
        \\    from_quote = |t| Ok({ t: t })
        \\
        \\    is_eq : Repro, Str -> Bool
        \\    is_eq = |_, _| True
        \\
        \\    rank : Repro -> U64
        \\    rank = |value| match value {
        \\        "low" => 1
        \\        _ => 2
        \\    }
        \\}
        \\
    , &.{"Type Mismatch"});
}
