//! Runs five specs through the test harness's process pool on one worker, one
//! of which crashes and one of which never finishes, and prints what the pool
//! reported for each. With the argument `parts` it does the same for specs
//! made of separately reported parts. `worker_pool_test.zig` checks the output.

const std = @import("std");
const harness = @import("test_harness");
const posix = std.posix;
const Allocator = std.mem.Allocator;

const Spec = enum { first, crashes, after_crash, hangs, after_hang };

const Result = enum(u8) { pass, crash, timeout };

const specs = std.enums.values(Spec);

const spec_timeout_ms: u64 = 2_000;

fn runSpec(io: std.Io, _: Allocator, spec: Spec, _: u64) Result {
    return switch (spec) {
        .first, .after_crash, .after_hang => .pass,
        .crashes => @panic("worker_pool_fixture: this spec crashes on purpose"),
        .hangs => while (true) {
            std.Io.sleep(io, std.Io.Duration.fromMilliseconds(100), .awake) catch {};
        },
    };
}

fn serialize(fd: posix.fd_t, result: Result) void {
    harness.writeAll(fd, &.{@backingInt(result)});
}

fn serializeStreamed(fd: posix.fd_t, result: Result) void {
    harness.writeFrameHeader(fd, 1);
    serialize(fd, result);
}

fn deserialize(bytes: []const u8, _: Allocator) ?Result {
    if (bytes.len != 1) return null;
    return std.enums.fromInt(Result, bytes[0]);
}

fn stabilizeResult(_: Allocator, result: Result) Result {
    return result;
}

fn getName(spec: Spec) []const u8 {
    return @tagName(spec);
}

const Pool = harness.ProcessPool(Spec, Result, .{
    .runTest = &runSpec,
    .serialize = &serialize,
    .serializeStreamed = &serializeStreamed,
    .deserialize = &deserialize,
    .default_result = .crash,
    .timeout_result = .timeout,
    .stabilizeResult = &stabilizeResult,
    .getName = &getName,
});

const part_count = 3;

const PartStatus = enum(u8) { not_run, pass, fail, timeout };

const PartedSpec = struct {
    name: []const u8,
    second_part: enum { passes, crashes, hangs },
    skipped: u32 = 0,
};

const PartedResult = extern struct {
    status: Result,
    parts: [part_count]PartStatus,
};

const parted_specs = [_]PartedSpec{
    .{ .name = "crashes", .second_part = .crashes },
    .{ .name = "hangs", .second_part = .hangs },
    .{ .name = "passes", .second_part = .passes },
};

fn isSkipped(skipped: u32, part: usize) bool {
    return skipped & (@as(u32, 1) << @intCast(part)) != 0;
}

fn runPartedSpec(io: std.Io, gpa: Allocator, spec: PartedSpec, timeout_ms: u64) PartedResult {
    var result = PartedResult{ .status = .pass, .parts = @splat(.not_run) };
    for (&result.parts, 0..) |*part, index| {
        if (isSkipped(spec.skipped, index)) continue;
        harness.reportProgress(std.mem.asBytes(&result));
        if (index == 1) switch (spec.second_part) {
            .passes => {},
            .crashes => _ = runSpec(io, gpa, .crashes, timeout_ms),
            .hangs => _ = runSpec(io, gpa, .hangs, timeout_ms),
        };
        part.* = .pass;
    }
    return result;
}

fn serializeParted(fd: posix.fd_t, result: PartedResult) void {
    harness.writeAll(fd, std.mem.asBytes(&result));
}

fn serializePartedStreamed(fd: posix.fd_t, result: PartedResult) void {
    harness.writeFrameHeader(fd, @sizeOf(PartedResult));
    serializeParted(fd, result);
}

fn deserializeParted(bytes: []const u8, _: Allocator) ?PartedResult {
    if (bytes.len != @sizeOf(PartedResult)) return null;
    return std.mem.bytesToValue(PartedResult, bytes);
}

fn stabilizePartedResult(_: Allocator, result: PartedResult) PartedResult {
    return result;
}

fn getPartedName(spec: PartedSpec) []const u8 {
    return spec.name;
}

const PartedTestParts = harness.TestParts(PartedSpec, PartedResult);

fn mergeParted(_: Allocator, earlier: PartedResult, later: PartedResult) PartedResult {
    var result = earlier;
    for (&result.parts, later.parts) |*part, later_part| {
        if (part.* == .not_run) part.* = later_part;
    }
    return result;
}

fn resolveLostParted(
    gpa: Allocator,
    earlier: ?PartedResult,
    progress: ?PartedResult,
    loss: harness.WorkerLoss,
) PartedTestParts.Resolution {
    const reported = progress.?;
    var result = if (earlier) |before| mergeParted(gpa, before, reported) else reported;
    result.status = switch (loss) {
        .crashed => .crash,
        .timed_out => .timeout,
    };
    const lost_part = std.mem.findScalar(PartStatus, &result.parts, .not_run).?;
    result.parts[lost_part] = switch (loss) {
        .crashed => .fail,
        .timed_out => .timeout,
    };
    var finished: u32 = 0;
    for (0..lost_part + 1) |index| finished |= @as(u32, 1) << @intCast(index);
    return .{ .result = result, .rerun_skipping = if (loss == .crashed) finished else null };
}

fn skipParts(spec: *PartedSpec, finished: u32) void {
    spec.skipped = finished;
}

const PartedPool = harness.ProcessPool(PartedSpec, PartedResult, .{
    .runTest = &runPartedSpec,
    .serialize = &serializeParted,
    .serializeStreamed = &serializePartedStreamed,
    .deserialize = &deserializeParted,
    .default_result = .{ .status = .crash, .parts = @splat(.not_run) },
    .timeout_result = .{ .status = .timeout, .parts = @splat(.not_run) },
    .stabilizeResult = &stabilizePartedResult,
    .getName = &getPartedName,
    .parts = .{
        .resolveLostWorker = &resolveLostParted,
        .mergeRerun = &mergeParted,
        .skipParts = &skipParts,
    },
});

fn runParted(io: std.Io, gpa: Allocator, arena: Allocator, cli: harness.StandardArgs, template: []const []const u8) !void {
    if (PartedPool.runWorkerMode(io, cli, &parted_specs, spec_timeout_ms)) return;
    var results: [parted_specs.len]PartedResult = undefined;
    PartedPool.run(io, &parted_specs, &results, 1, spec_timeout_ms, gpa, template);
    for (parted_specs, results) |spec, result| {
        const line = try std.fmt.allocPrint(arena, "{s}: {s} ({s}, {s}, {s})\n", .{
            spec.name,
            @tagName(result.status),
            @tagName(result.parts[0]),
            @tagName(result.parts[1]),
            @tagName(result.parts[2]),
        });
        harness.writeAll(harness.stdoutFd(), line);
    }
}

/// Runs the specs on one worker, or serves as that worker when the pool
/// started this process as one.
pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const arena = init.arena.allocator();
    const cli = try harness.parseStandardArgs(arena, init.minimal.args);
    const template = try harness.buildWorkerArgvTemplate(io, arena, init.minimal.args);
    if (cli.positional.len != 0) return runParted(io, init.gpa, arena, cli, template);
    if (Pool.runWorkerMode(io, cli, specs, spec_timeout_ms)) return;

    var results: [specs.len]Result = @splat(.crash);
    Pool.run(io, specs, &results, 1, spec_timeout_ms, init.gpa, template);

    for (specs, results) |spec, result| {
        const line = try std.fmt.allocPrint(arena, "{s}: {s}\n", .{ @tagName(spec), @tagName(result) });
        harness.writeAll(harness.stdoutFd(), line);
    }
}
