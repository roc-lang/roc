//! Regression tests for https://github.com/roc-lang/roc/issues/13565.
//!
//! A `where` clause on a record's row variable is a requirement on the whole
//! record, whatever shape its method has: the method need not take the record
//! as its first argument (the codec shape `fmt -> (rest, ...)`), and a record
//! type in the method's signature that ends in the same row variable stays a
//! record ending in it.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;
const reporting = @import("reporting");

const CheckErrorsError = compile_build.InitError ||
    compile_build.BuildRootError ||
    std.Io.Dir.RealPathFileAllocError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Writer.Error ||
    std.mem.Allocator.Error ||
    error{ TestUnexpectedResult, TestExpectedEqual };

/// Check `source` as `file_name` and return the plain-text rendering of each
/// error it reports, in report order. The caller frees each text and the
/// list.
fn checkErrorTexts(file_name: []const u8, source: []const u8) CheckErrorsError![][]u8 {
    const gpa = std.testing.allocator;
    const io = std.testing.io;

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.writeFile(io, .{ .sub_path = file_name, .data = source });

    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp.dir.realPathFileAlloc(io, file_name, gpa);
    defer gpa.free(module_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build_env.deinit();

    build_env.build(module_path) catch {};

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var texts: std.ArrayList([]u8) = .empty;
    errdefer {
        for (texts.items) |text| gpa.free(text);
        texts.deinit(gpa);
    }
    for (drained) |module_reports| {
        for (module_reports.reports) |*report| {
            if (!report.severity.isError()) continue;
            var rendered: std.Io.Writer.Allocating = .init(gpa);
            defer rendered.deinit();
            try reporting.renderReportToPlain(report, &rendered.writer, reporting.ReportingConfig.initForTesting());
            try texts.append(gpa, try gpa.dupe(u8, rendered.written()));
        }
    }
    return texts.toOwnedSlice(gpa);
}

fn freeTexts(texts: [][]u8) void {
    for (texts) |text| std.testing.allocator.free(text);
    std.testing.allocator.free(texts);
}

/// Check `source` as `file_name` and count the errors it reports.
fn checkErrors(file_name: []const u8, source: []const u8) CheckErrorsError!usize {
    const texts = try checkErrorTexts(file_name, source);
    defer freeTexts(texts);
    return texts.len;
}

/// Check `source` as `file_name` and expect exactly one error: a missing
/// `method` reported against the record `blamed`.
fn expectMissingMethodOn(file_name: []const u8, source: []const u8, method: []const u8, blamed: []const u8) CheckErrorsError!void {
    const texts = try checkErrorTexts(file_name, source);
    defer freeTexts(texts);
    errdefer for (texts) |text| std.debug.print("reported:\n{s}\n", .{text});
    try std.testing.expectEqual(@as(usize, 1), texts.len);
    const text = texts[0];
    const named = try std.fmt.allocPrint(std.testing.allocator, "does not have a method named {s}, is:", .{method});
    defer std.testing.allocator.free(named);
    const named_at = std.mem.find(u8, text, named) orelse return error.TestUnexpectedResult;
    const after = std.mem.trimStart(u8, text[named_at + named.len ..], " \n");
    try std.testing.expect(std.mem.startsWith(u8, after, blamed));
}

test "issue 13565: a row requirement whose method takes the value second checks" {
    try std.testing.expectEqual(@as(usize, 0), try checkErrors("G.roc",
        \\G := [G].{
        \\    get_id : { id : Str, ..rest } -> Str where [rest.encoder_for : fmt -> (rest, st -> Try(st, []))]
        \\    get_id = |r| r.id
        \\}
        \\
    ));
}

test "issue 13565: a row requirement whose method names a record ending in the row checks" {
    try std.testing.expectEqual(@as(usize, 0), try checkErrors("M.roc",
        \\M := [M].{
        \\    get_id : { id : Str, ..rest } -> Str where [rest.merge : rest, { id : Str, ..rest } -> Str]
        \\    get_id = |r| r.id
        \\}
        \\
    ));
}

test "issue 13565: a plain record lacking a row requirement's method is reported at the use" {
    try expectMissingMethodOn("U2.roc",
        \\U2 := [F].{
        \\    make : { id : Str, ..new } -> Str where [new.to_text : U2 -> ({ id : Str, ..new } -> Str)]
        \\    make = |_r| "x"
        \\}
        \\
        \\expect U2.make({ id: "a", n: 1 }) == "x"
        \\
    , "to_text", "{ id: Str, n: a }\n      where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]");
}

test "issue 13565: a missing row requirement method is reported against the record, not the method's first argument" {
    try expectMissingMethodOn("U1.roc",
        \\U1 := [F].{
        \\    make : { id : Str, ..new } -> Str where [new.to_text : U1 -> (new -> Str)]
        \\    make = |_r| "x"
        \\}
        \\
        \\expect U1.make({ id: "a", n: 1 }) == "x"
        \\
    , "to_text", "{ id: Str, n: a }\n      where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]");
}

test "issue 13565: a body encodes a record whose row requires an encoder" {
    try std.testing.expectEqual(@as(usize, 0), try checkErrors("E.roc",
        \\E := [E].{
        \\    encode : { id : Str, ..rest } -> Str where [rest.Json.Encodable([])]
        \\    encode = |r| Json.to_str(r)
        \\}
        \\
        \\expect E.encode({ id: "a", n: 1.U8 }) == "{\"id\":\"a\",\"n\":1}"
        \\
    ));
}
