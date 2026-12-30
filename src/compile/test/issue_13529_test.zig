//! Regression test for https://github.com/roc-lang/roc/issues/13529.
//!
//! `Coordinator.collectImportedArtifactViews` returns one view per module the
//! root's lowering sees, so its work must grow linearly with that number of
//! modules. Each view it adds must not cost a scan of the views it already
//! holds. The app here imports N modules, and the test counts the user-space
//! instructions a single call retires at N = 16, 32 and 64. Doubling N may at
//! most roughly double the increase.
const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const compiler_identity = @import("compiler_identity");
const eval = @import("eval");
const roc_target = @import("roc_target");
const CoreCtx = @import("ctx").CoreCtx;
const Coordinator = @import("../coordinator.zig").Coordinator;
const is_freestanding = @import("../threading.zig").is_freestanding;

const linux = std.os.linux;

const echo_platform = [_]struct { path: []const u8, source: []const u8 }{
    .{ .path = ".roc_echo_platform/main.roc", .source =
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
    },
    .{ .path = ".roc_echo_platform/Echo.roc", .source =
    \\Echo := [].{
    \\    line! : Str => {}
    \\}
    },
};

/// A user-space instruction counter for the calling thread.
const InstructionCounter = struct {
    fd: linux.fd_t,

    fn open() error{InstructionCounterUnavailable}!InstructionCounter {
        var attr: linux.perf_event_attr = .{
            .type = .HARDWARE,
            .config = @backingInt(linux.PERF.COUNT.HW.INSTRUCTIONS),
            .flags = .{ .disabled = true, .exclude_kernel = true, .exclude_hv = true },
        };
        const rc = linux.perf_event_open(&attr, 0, -1, -1, linux.PERF.FLAG.FD_CLOEXEC);
        if (linux.errno(rc) != .SUCCESS) return error.InstructionCounterUnavailable;
        return .{ .fd = @intCast(rc) };
    }

    fn close(self: InstructionCounter) void {
        _ = linux.close(self.fd);
    }

    fn start(self: InstructionCounter) void {
        _ = linux.ioctl(self.fd, linux.PERF.EVENT_IOC.RESET, 0);
        _ = linux.ioctl(self.fd, linux.PERF.EVENT_IOC.ENABLE, 0);
    }

    fn stop(self: InstructionCounter) error{InstructionCounterUnavailable}!u64 {
        _ = linux.ioctl(self.fd, linux.PERF.EVENT_IOC.DISABLE, 0);
        var count: u64 = 0;
        const rc = linux.read(self.fd, std.mem.asBytes(&count), @sizeOf(u64));
        if (linux.errno(rc) != .SUCCESS or rc != @sizeOf(u64)) return error.InstructionCounterUnavailable;
        return count;
    }
};

test "issue 13529: collecting a root's imported artifact views grows linearly with the modules it sees" {
    if (comptime is_freestanding or builtin.os.tag != .linux) return error.SkipZigTest;

    // For each module count: write an app importing that many modules,
    // check it, and keep the fewest instructions one
    // `collectImportedArtifactViews` call on its root retires over several
    // calls.
    var counts: [3]u64 = undefined;
    for ([_]usize{ 16, 32, 64 }, &counts) |module_count, *count| {
        const allocator = std.testing.allocator;
        const io = std.testing.io;
        var tmp_dir = std.testing.tmpDir(.{});
        defer tmp_dir.cleanup();
        for (echo_platform) |file| {
            if (std.fs.path.dirname(file.path)) |dir| try tmp_dir.dir.createDirPath(io, dir);
            try tmp_dir.dir.writeFile(io, .{ .sub_path = file.path, .data = file.source });
        }

        var app_source = std.ArrayList(u8).empty;
        defer app_source.deinit(allocator);
        try app_source.appendSlice(allocator, "app [main!] { pf: platform \"./.roc_echo_platform/main.roc\" }\n");
        try app_source.appendSlice(allocator, "import pf.Echo\n");
        for (0..module_count) |i| {
            try app_source.print(allocator, "import M{d}\n", .{i});
            var name_buf: [32]u8 = undefined;
            const name = try std.fmt.bufPrint(&name_buf, "M{d}.roc", .{i});
            var source_buf: [128]u8 = undefined;
            const source = try std.fmt.bufPrint(&source_buf, "M{d} := [].{{\n    value : U64\n    value = {d}\n}}\n", .{ i, i });
            try tmp_dir.dir.writeFile(io, .{ .sub_path = name, .data = source });
        }
        try app_source.appendSlice(allocator, "main! = |_args| {\n    total = 0");
        for (0..module_count) |i| try app_source.print(allocator, " + M{d}.value", .{i});
        try app_source.appendSlice(allocator, "\n    Echo.line!(total.to_str())\n    Ok({})\n}\n");
        try tmp_dir.dir.writeFile(io, .{ .sub_path = "main.roc", .data = app_source.items });

        const app_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", allocator);
        defer allocator.free(app_path);
        var builtin_modules = try eval.BuiltinModules.init(allocator, io);
        defer builtin_modules.deinit();
        var coord = try Coordinator.init(
            allocator,
            .single_threaded,
            1,
            roc_target.RocTarget.detectNative(),
            &builtin_modules,
            compiler_identity.compiler_compatibility_id,
            null,
            CoreCtx.os(allocator, allocator, io),
            .boxy,
        );
        defer coord.deinit();
        coord.enable_hosted_transform = true;
        var arena = base.SingleThreadArena.init(allocator);
        defer arena.deinit();
        try coord.start();
        try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path });
        try coord.coordinatorLoop();
        try std.testing.expect(!coord.hasUserErrors());
        try coord.finishCheckedProgram(.executable_artifacts);
        try std.testing.expect(!coord.hasUserErrors());

        const root = coord.appRootCheckedArtifact();
        // The root's lowering sees every imported module.
        try std.testing.expect(root.lowering_visibility.module_ids.items().len >= module_count);

        // Instruction counts are the measure; a machine that does not expose
        // hardware counters to this process cannot take it.
        const counter = InstructionCounter.open() catch return error.SkipZigTest;
        defer counter.close();
        var fewest: u64 = std.math.maxInt(u64);
        for (0..5) |_| {
            var call_arena = base.SingleThreadArena.init(allocator);
            defer call_arena.deinit();
            counter.start();
            const views = try coord.collectImportedArtifactViews(call_arena.allocator(), root);
            const instructions = try counter.stop();
            try std.testing.expect(views.len >= module_count);
            fewest = @min(fewest, instructions);
        }
        count.* = fewest;
    }
    const at_16 = counts[0];
    const at_32 = counts[1];
    const at_64 = counts[2];

    try std.testing.expect(at_32 > at_16);
    const first_stretch = at_32 - at_16;
    const second_stretch = at_64 - at_32;
    // Linear work doubles the increase when the module count doubles; allow
    // a quarter more for allocator noise.
    if (second_stretch * 4 > first_stretch * 10) {
        std.debug.print(
            "collectImportedArtifactViews retired {d}, {d} and {d} instructions for 16, 32 and 64 imported modules\n",
            .{ at_16, at_32, at_64 },
        );
        return error.ImportedArtifactViewCollectionGrewSuperlinearly;
    }
}
