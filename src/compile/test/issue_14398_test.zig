//! Regression test for https://github.com/roc-lang/roc/issues/14398.
//!
//! A generic function may declare a format type in its body, name its own type
//! variable in that format's methods, and encode with it when another module
//! calls it. The caller compiles without diagnostics, and the call evaluates
//! to the encoded value.
//!
//! Each program is checked under several spellings of `Lib` that differ only
//! in a trailing comment. Modules are identified by their content, and the
//! result may not depend on those identities.

const std = @import("std");
const base = @import("base");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

const platform_main =
    \\platform ""
    \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
    \\    exposes [Echo]
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\    hosted { "roc_echo_line": Echo.line! }
    \\import Echo
    \\main_for_host! : List(Str) => I8
    \\main_for_host! = |args|
    \\    match main!(args) {
    \\        Ok({}) => 0
    \\        Err(Exit(code)) => code
    \\        Err(_) => 1
    \\    }
    \\
;

const platform_echo =
    \\Echo := [].{
    \\    line! : Str => {}
    \\}
    \\
;

/// How many spellings of `Lib` each program is checked under.
const spelling_count = 8;

const CheckError = std.mem.Allocator.Error ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.RealPathFileAllocError ||
    compile_build.InitError ||
    compile_build.BuildRootError ||
    error{TestUnexpectedResult};

/// Expect no diagnostics from `main_source` under every spelling of
/// `lib_source` and both specialization strategies.
fn expectEverySpellingChecksCleanly(lib_source: []const u8, main_source: []const u8) CheckError!void {
    const gpa = std.testing.allocator;
    for (0..spelling_count) |spelling| {
        const spelled = try std.fmt.allocPrint(gpa, "{s}# spelling {d}\n", .{ lib_source, spelling });
        defer gpa.free(spelled);
        for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
            try expectChecksCleanly(spelled, main_source, strategy);
        }
    }
}

/// Check the app `main_source`, which imports `lib_source` as `Lib`, and expect no
/// diagnostics. Compile-time evaluation runs `main_source`'s constants, so a
/// constant that crashes is a diagnostic.
fn expectChecksCleanly(lib_source: []const u8, main_source: []const u8, strategy: base.SpecializationStrategy) CheckError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(io, ".roc_echo_platform");
    try tmp.dir.writeFile(io, .{ .sub_path = ".roc_echo_platform/main.roc", .data = platform_main });
    try tmp.dir.writeFile(io, .{ .sub_path = ".roc_echo_platform/Echo.roc", .data = platform_echo });
    try tmp.dir.writeFile(io, .{ .sub_path = "Lib.roc", .data = lib_source });
    try tmp.dir.writeFile(io, .{ .sub_path = "Main.roc", .data = main_source });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Main.roc", gpa);
    defer gpa.free(path);

    var build = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
    defer build.deinit();
    try build.build(path);
    const reports = try build.drainReports();
    defer build.freeDrainedReports(reports);
    var report_count: usize = 0;
    for (reports) |module_reports| for (module_reports.reports) |report| {
        std.debug.print("unexpected report: {s}\n", .{report.title});
        report_count += 1;
    };
    try std.testing.expect(report_count == 0);
}

test "issue 14398: an imported generic function encodes with a format declared in its body" {
    try expectEverySpellingChecksCleanly(
        \\Lib :: [].{
        \\    encode : a -> Try(Str, [])
        \\    encode = |_x| {
        \\        Format := [Default].{
        \\            rename_field = |_, name| name
        \\            encode_record = |state, _, write_fields| write_fields(state, |s, _name, write_value| write_value(s))
        \\            encode_str = |value, state| {
        \\                _unused : List(a)
        \\                _unused = []
        \\                Ok(state.concat(value))
        \\            }
        \\        }
        \\
        \\        encoder_for : value -> (value, Str -> Try(Str, []))
        \\            where [value.encoder_for : Format -> (value, Str -> Try(Str, []))]
        \\        encoder_for = |_| {
        \\            Shape : value
        \\            Shape.encoder_for(Format.Default)
        \\        }
        \\
        \\        encoder_for({ name: "" })({ name: "abc" }, "")
        \\    }
        \\}
        \\
    ,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\import Lib
        \\
        \\encoded : Bool
        \\encoded = if Lib.encode(5.U64) == Ok("abc") Bool.True else {
        \\    crash "the encoded record is wrong"
        \\}
        \\
        \\main! = |_args| {
        \\    Echo.line!(Str.inspect(encoded))
        \\    Ok({})
        \\}
        \\
    );
}

test "issue 14398: a body-local format's method naming the body's variable can have its own where clause" {
    try expectEverySpellingChecksCleanly(
        \\Lib :: [].{
        \\    encode : a -> Try({ name : Str }, [])
        \\    encode = |_x| {
        \\        Format := [Default].{
        \\            rename_field = |_, name| name
        \\            encode_record = |state, _, write_fields| write_fields(state, |s, _name, write_value| write_value(s))
        \\
        \\            encode_str : Str, { name : Str } -> Try({ name : Str }, [])
        \\            encode_str = |value, state| {
        \\                _unused : List(a)
        \\                _unused = []
        \\                Ok({ name: state.name.concat(value) })
        \\            }
        \\
        \\            encode_u64 : U64, s -> Try(s, [])
        \\                where [s.encoder_for : Format -> (s, s -> Try(s, []))]
        \\            encode_u64 = |_, state| {
        \\                Shape : s
        \\                Shape.encoder_for(Format.Default)(state, state)
        \\            }
        \\        }
        \\
        \\        encode_with : value, { name : Str } -> Try({ name : Str }, [])
        \\            where [value.encoder_for : Format -> (value, { name : Str } -> Try({ name : Str }, []))]
        \\        encode_with = |v, state| {
        \\            Shape : value
        \\            Shape.encoder_for(Format.Default)(v, state)
        \\        }
        \\
        \\        encode_with({ count: 7.U64 }, { name: "ab" })
        \\    }
        \\}
        \\
    ,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\import Lib
        \\
        \\encoded : Bool
        \\encoded = if Lib.encode(5.U64) == Ok({ name: "abab" }) Bool.True else {
        \\    crash "the encoded record is wrong"
        \\}
        \\
        \\main! = |_args| {
        \\    Echo.line!(Str.inspect(encoded))
        \\    Ok({})
        \\}
        \\
    );
}
