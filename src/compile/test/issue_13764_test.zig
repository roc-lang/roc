//! Regression tests for https://github.com/roc-lang/roc/issues/13764.
//!
//! A nominal whose backing extends a union with a row parameter, as in
//! `T(r) := [A([B, ..r])]`, applied to a row holding the same tag with another
//! payload, as in `T([B(U8)])`, has a backing that holds `B` twice with
//! different payloads. Checking reports that as a conflicting tag instead of
//! leaving it for checked-artifact publication, which opens the backing. An
//! argument that is no row of the kind the backing extends is a type mismatch,
//! and an application whose repeated tag has the same payload is accepted.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const CheckError = std.mem.Allocator.Error || compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError || error{ TestUnexpectedResult, TestExpectedEqual };

test "issue 13764: a nominal's row argument repeating a backing head tag at another arity is a conflicting tag" {
    try expectErrors(
        \\module [f]
        \\
        \\T(r) := [A([B, ..r])]
        \\f : T([B(U8)]) -> U8
        \\f = |_| 0
    , &.{"Conflicting Tag"});
}

test "issue 13764: an annotation-only use of a nominal's row argument repeating a backing head tag at another arity is a conflicting tag" {
    try expectErrors(
        \\module [x]
        \\
        \\T(r) := [A([B, ..r])]
        \\x : T([B(U8)])
        \\x = crash ""
    , &.{"Conflicting Tag"});
}

test "issue 13764: a nominal's row argument repeating a backing head field with another type is a conflicting field" {
    try expectErrors(
        \\module [f]
        \\
        \\T(r) := [A({ a : U8, ..r })]
        \\f : T({ a : Str }) -> U8
        \\f = |_| 0
    , &.{"Conflicting Field"});
}

test "issue 13764: a record argument for a nominal's tag row extension is a type mismatch" {
    try expectErrors(
        \\module [f]
        \\
        \\T(r) := [A([B, ..r])]
        \\f : T({ a : U8 }) -> U8
        \\f = |_| 0
    , &.{"Type Mismatch"});
}

test "issue 13764: a nominal's row argument repeating a backing head tag with the same payload checks" {
    try expectErrors(
        \\module [f]
        \\
        \\T(a, r) := [A([B(a), ..r])]
        \\f : T(_, [B(U8)]) -> U8
        \\f = |_| 0
    , &.{});
}

/// Check a single module on its own, as `roc check` does, and expect exactly
/// the error reports titled `expected`, in order; every other report must be a
/// warning.
fn expectErrors(source: []const u8, expected: []const []const u8) CheckError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{ .sub_path = "main.roc", .data = source });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", gpa);
    defer gpa.free(module_path);
    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build_env.deinit();
    try build_env.build(module_path);

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);
    var errors: usize = 0;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            if (report.severity == .warning) continue;
            try std.testing.expect(errors < expected.len);
            try std.testing.expectEqualStrings(expected[errors], report.title);
            errors += 1;
        }
    }
    try std.testing.expectEqual(expected.len, errors);
}
