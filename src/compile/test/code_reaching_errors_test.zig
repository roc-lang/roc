//! Code whose settled types reach a reported error is retired before post-check
//! lowering, whichever relation made the error, so lowering such a program
//! reports what checking reported and nothing else.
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

test "a match whose list pattern has elements the scrutinee cannot hold is retired" {
    try expectReports(
        \\v = match [] {
        \\    [A, {}] => 0
        \\}
        \\
        \\main! = |_args| Ok({})
        \\
    , &.{"Type Mismatch"});
}

test "a match on a diverging call whose list pattern mixes element types is retired" {
    try expectReports(
        \\v = match (|| crash "x")() {
        \\    [A, (_, _)] => {}
        \\}
        \\
        \\main! = |_args| Ok({})
        \\
    , &.{"Type Mismatch"});
}

test "a local function annotated with undeclared types retires the code that uses it" {
    try expectReports(
        \\make_map = |f| {
        \\    _wrapped : I -> I
        \\    _wrapped = |t| {
        \\        value : a
        \\        value = t
        \\        f(value).ee()
        \\    }
        \\}
        \\m = make_map(|x| x)
        \\
        \\main! = |_args| Ok({})
        \\
    , &.{ "Undeclared Type", "Undeclared Type" });
}

test "a value whose type satisfies only one of two required format methods is retired" {
    try expectReports(
        \\Formats := [].{
        \\    Left := [L].{
        \\        a.Readable : where [a.read : Left -> a]
        \\    }
        \\
        \\    Right := [R].{
        \\        a.Readable : where [a.read : Right -> a]
        \\    }
        \\
        \\    both : {} -> a where [a.Left.Readable, a.Right.Readable]
        \\    both = |_| crash "never called"
        \\}
        \\
        \\Thing := [T].{
        \\    read : Formats.Left -> Thing
        \\    read = |_| T
        \\}
        \\
        \\thing : Thing
        \\thing = Formats.both({})
        \\
        \\main! = |_args| {
        \\    echo!("reached main")
        \\    Ok({})
        \\}
        \\
    , &.{"Type Mismatch"});
}

test "a row variable ending both a tag union and a record keeps no requirement on the rejected union" {
    try expectReports(
        \\f : ([B, ..r], {..r}) -> {} where [r.m : r -> {}]
        \\f = |_| {}
        \\
        \\main! = |_args| Ok({})
        \\
    , &.{"Type Mismatch"});
}

test "a parser is not derived for a format whose method annotation names an undeclared type" {
    try expectReports(
        \\Format := [Other].{
        \\    parse_record_start : Format, U64 -> Try([Counted({ len : U64, rest : U64 }), Uncounted(U64)], [FormatError])
        \\    parse_record_start = |_, n| Ok(Uncounted(n))
        \\
        \\    parse_record_field : Format, Encoding.FieldName.FieldNames(_shape), U64 -> Try([Done(U64)], Missing)
        \\    parse_record_field = |_, _, n| Ok(Done(n))
        \\
        \\    parse_record_after_field : Format, U64 -> Try([Continue(U64), Done(U64)], [FormatError])
        \\    parse_record_after_field = |_, n| Ok(Done(n))
        \\
        \\    rename_field : Format, Str -> Str
        \\    rename_field = |_, s| s
        \\
        \\    invalid_value : Format, U64 -> [FormatError]
        \\    invalid_value = |_, _| FormatError
        \\
        \\    skip_record_field : Format, U64 -> Try(U64, [FormatError])
        \\    skip_record_field = |_, n| Ok(n)
        \\}
        \\
        \\parser_with : format, shape -> (U64 -> Try({ value : shape, rest : U64 }, [FormatError])) where [shape.parser_for : format -> (U64 -> Try({ value : shape, rest : U64 }, [FormatError]))]
        \\parser_with = |format, _| {
        \\    Shape : shape
        \\    Shape.parser_for(format)
        \\}
        \\
        \\stored = parser_with(Format.Other, {})
        \\
        \\main! = |_args| Ok({})
        \\
    , &.{"Undeclared Type"});
}

test "names a destructuring reassignment introduces bind nothing when its pattern reaches an error" {
    try expectReports(
        \\make : {} -> (Str, List(Nope))
        \\make = |_| ("a", [])
        \\
        \\main! = |_args| {
        \\    var $items = []
        \\    (word, $items) = make({})
        \\    echo!(word)
        \\    echo!(Str.join_with($items, ""))
        \\    Ok({})
        \\}
        \\
    , &.{"Undeclared Type"});
}

test "names a destructuring reassignment introduces bind nothing when its value is rejected" {
    try expectReports(
        \\main! = |_args| {
        \\    var $x = "ok"
        \\    echo!($x)
        \\    (word, $x) = nope
        \\    echo!(word)
        \\    Ok({})
        \\}
        \\
    , &.{"Name Not In Scope"});
}

test "names a destructuring reassignment introduces bind nothing when a variable it reassigns has another type" {
    try expectReports(
        \\main! = |_args| {
        \\    var $x = "ok"
        \\    echo!($x)
        \\    (word, $x) = ("a", 2.U64)
        \\    echo!(word)
        \\    Ok({})
        \\}
        \\
    , &.{"Type Mismatch"});
}

test "a variable a destructuring reassignment introduces binds nothing when the reassignment is rejected" {
    try expectReports(
        \\main! = |_args| {
        \\    var $x = "ok"
        \\    echo!($x)
        \\    (var $y, $x) = nope
        \\    echo!($y)
        \\    Ok({})
        \\}
        \\
    , &.{"Name Not In Scope"});
}

test "a parser is not derived over a field whose own parser_for names an undeclared type" {
    try expectReports(
        \\Format := [Other].{
        \\    parse_record_start : Format, U64 -> Try([Counted({ len : U64, rest : U64 }), Uncounted(U64)], [FormatError])
        \\    parse_record_start = |_, n| Ok(Uncounted(n))
        \\
        \\    parse_record_field : Format, Encoding.FieldName.FieldNames(_shape), U64 -> Try([Done(U64)], [FormatError])
        \\    parse_record_field = |_, _, n| Ok(Done(n))
        \\
        \\    parse_record_after_field : Format, U64 -> Try([Continue(U64), Done(U64)], [FormatError])
        \\    parse_record_after_field = |_, n| Ok(Done(n))
        \\
        \\    rename_field : Format, Str -> Str
        \\    rename_field = |_, s| s
        \\
        \\    invalid_value : Format, U64 -> [FormatError]
        \\    invalid_value = |_, _| FormatError
        \\
        \\    missing_field : Format, Str -> [FormatError]
        \\    missing_field = |_, _| FormatError
        \\
        \\    skip_record_field : Format, U64 -> Try(U64, [FormatError])
        \\    skip_record_field = |_, n| Ok(n)
        \\}
        \\
        \\parser_with : format, shape -> (U64 -> Try({ value : shape, rest : U64 }, [FormatError])) where [shape.parser_for : format -> (U64 -> Try({ value : shape, rest : U64 }, [FormatError]))]
        \\parser_with = |format, _| {
        \\    Shape : shape
        \\    Shape.parser_for(format)
        \\}
        \\
        \\Thing := [T].{
        \\    parser_for : Format -> (U64 -> Try({ value : Thing, rest : U64 }, Nope))
        \\    parser_for = |_| |n| Ok({ value: Thing.T, rest: n })
        \\}
        \\
        \\stored = parser_with(Format.Other, { a: Thing.T })
        \\
        \\main! = |_args| Ok({})
        \\
    , &.{"Undeclared Type"});
}
