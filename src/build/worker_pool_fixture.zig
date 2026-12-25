//! Runs five specs through the test harness's process pool on one worker, one
//! of which crashes and one of which never finishes, and prints what the pool
//! reported for each. `worker_pool_test.zig` checks the output.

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

/// Runs the specs on one worker, or serves as that worker when the pool
/// started this process as one.
pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const arena = init.arena.allocator();
    const cli = try harness.parseStandardArgs(arena, init.minimal.args);
    if (Pool.runWorkerMode(io, cli, specs, spec_timeout_ms)) return;

    const template = try harness.buildWorkerArgvTemplate(io, arena, init.minimal.args);
    var results: [specs.len]Result = @splat(.crash);
    Pool.run(io, specs, &results, 1, spec_timeout_ms, init.gpa, template);

    for (specs, results) |spec, result| {
        const line = try std.fmt.allocPrint(arena, "{s}: {s}\n", .{ @tagName(spec), @tagName(result) });
        harness.writeAll(harness.stdoutFd(), line);
    }
}
