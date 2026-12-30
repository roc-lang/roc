//! Regression test for https://github.com/roc-lang/roc/issues/13522.
//!
//! Each link of a chain of generic hooks logs an interpolated string and
//! forwards to the previous link, so every link carries the open literal
//! obligations of all the links below it. Publishing those obligations must
//! not mint a fresh checked type root for every forwarded obligation: the
//! checked type store must grow linearly with the chain's length.

const std = @import("std");
const roc_target = @import("roc_target");
const BuildEnv = @import("../compile_build.zig").BuildEnv;

fn setupFailed(err: anytype) error{TestUnexpectedResult} {
    std.debug.print("building the test module failed: {s}\n", .{@errorName(err)});
    return error.TestUnexpectedResult;
}

fn link(comptime i: usize) []const u8 {
    const forward = if (i == 1) "        Ok({})\n" else std.fmt.comptimePrint("        Worker.h{d}!(hooks)\n", .{i - 1});
    return std.fmt.comptimePrint(
        \\    h{d}! : _ => Try({{}}, _)
        \\    h{d}! = |hooks| {{
        \\        info! = hooks.log.info!
        \\        fetch! = hooks.fetch!
        \\        items : List({{ id : I64, name : Str }})
        \\        items = fetch!({{}})?
        \\        info!("h{d} ${{items.len().to_str()}}")
        \\
    , .{ i, i, i }) ++ forward ++ "    }\n\n";
}

fn chain(comptime n: usize) []const u8 {
    comptime var body: []const u8 = "";
    inline for (1..n + 1) |i| body = body ++ comptime link(i);
    return "Worker := [].{\n" ++ body ++ "}\n";
}

/// Check the chain as a type module and report how many roots its
/// checked type store holds.
fn checkedTypeRootCount(source: []const u8) error{TestUnexpectedResult}!usize {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    tmp.dir.writeFile(io, .{ .sub_path = "Worker.roc", .data = source }) catch |err| return setupFailed(err);
    const cwd = tmp.dir.realPathFileAlloc(io, ".", gpa) catch |err| return setupFailed(err);
    defer gpa.free(cwd);
    const path = tmp.dir.realPathFileAlloc(io, "Worker.roc", gpa) catch |err| return setupFailed(err);
    defer gpa.free(path);
    var build = BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss) catch |err| return setupFailed(err);
    defer build.deinit();
    build.build(path) catch |err| return setupFailed(err);
    const reports = build.drainReports() catch |err| return setupFailed(err);
    defer build.freeDrainedReports(reports);
    for (reports) |module_reports| for (module_reports.reports) |report| {
        std.debug.print("unexpected report: {s}\n", .{report.title});
        return error.TestUnexpectedResult;
    };
    const artifact = build.findModuleByPath(path).?.semanticData().?.checked_artifact.?;
    return artifact.checked_types.roots.items().len;
}

test "issue 13522: forwarding literal obligations along a hook chain keeps checked type roots linear" {
    const at_16 = try checkedTypeRootCount(comptime chain(16));
    const at_32 = try checkedTypeRootCount(comptime chain(32));
    const at_64 = try checkedTypeRootCount(comptime chain(64));

    try std.testing.expect(at_32 > at_16);
    // Doubling the chain from 32 to 64 links adds twice the links that
    // doubling it from 16 to 32 did, so linear growth adds at most twice the
    // roots; one root per forwarded obligation adds about four times as many.
    const first_stretch = at_32 - at_16;
    const second_stretch = at_64 - at_32;
    if (second_stretch > first_stretch * 2) {
        std.debug.print(
            "checked type store held {d}, {d} and {d} roots at chain lengths 16, 32 and 64\n",
            .{ at_16, at_32, at_64 },
        );
        return error.CheckedTypeRootsGrewSuperlinearly;
    }
}
