//! Shared runtime harness for parallel test runners.
//!
//! Provides a comptime-generic process pool, timing statistics, pipe I/O
//! helpers, and standardized CLI argument parsing. Used by:
//! - src/eval/test/parallel_runner.zig (eval expression tests)
//! - src/eval/test/host_effects_runner.zig (runtime host-effects tests)
//! - src/cli/test/parallel_cli_runner.zig (platform integration tests)
//! - src/lsp/test/parallel_integration_runner.zig (LSP integration tests)
//!
//! On POSIX the pool forks child processes, each running one test; results
//! are serialized over a pipe and collected by the single-threaded parent.
//! On Windows the pool spawns worker copies of the runner binary instead
//! (`ProcessPool.runChildPool`), driven through `--worker <idx>` /
//! `--worker-stream`; the worker side of that protocol lives in
//! `ProcessPool.runWorkerMode` so every runner shares one implementation.

const std = @import("std");
const builtin = @import("builtin");
const build_options = @import("build_options");
const collections = @import("collections");
pub const windows_job = @import("windows_job.zig");
pub const host_memory = @import("host_memory.zig");
const posix = std.posix;
const Allocator = std.mem.Allocator;

/// Monotonic timer replacement for std.time.Timer (removed in Zig 0.16).
pub const Timer = struct {
    start_ns: u64,

    pub const Error = error{UnsupportedClock};

    pub fn start() Error!Timer {
        return .{ .start_ns = monotonicNs() };
    }

    /// Returns elapsed nanoseconds since start.
    pub fn read(self: *Timer) u64 {
        return monotonicNs() - self.start_ns;
    }

    /// Returns elapsed nanoseconds and resets the timer.
    pub fn lap(self: *Timer) u64 {
        const now = monotonicNs();
        const elapsed = now - self.start_ns;
        self.start_ns = now;
        return elapsed;
    }
};

/// Returns a monotonic timestamp in nanoseconds, excluding time suspended so
/// a laptop's sleep is not charged to in-flight tests as a hang.
pub fn monotonicNs() u64 {
    if (builtin.os.tag == .linux) {
        var ts: std.os.linux.timespec = undefined;
        _ = std.os.linux.clock_gettime(.MONOTONIC, &ts);
        return @as(u64, @intCast(ts.sec)) * 1_000_000_000 + @as(u64, @intCast(ts.nsec));
    } else if (builtin.os.tag == .macos or builtin.os.tag == .freebsd) {
        var ts: std.c.timespec = undefined;
        _ = std.c.clock_gettime(awake_clock_id, &ts);
        return @as(u64, @intCast(ts.sec)) * 1_000_000_000 + @as(u64, @intCast(ts.nsec));
    } else if (builtin.os.tag == .windows) {
        const k32 = struct {
            extern "kernel32" fn QueryPerformanceCounter(lpPerformanceCount: *i64) callconv(.winapi) std.os.windows.BOOL;
            extern "kernel32" fn QueryPerformanceFrequency(lpFrequency: *i64) callconv(.winapi) std.os.windows.BOOL;
        };
        var counter: i64 = undefined;
        var freq: i64 = undefined;
        if (k32.QueryPerformanceCounter(&counter) == .FALSE) unreachable; // QueryPerformanceCounter always succeeds on Windows XP and later
        if (k32.QueryPerformanceFrequency(&freq) == .FALSE) unreachable; // QueryPerformanceFrequency always succeeds on Windows XP and later
        return @intCast(@divTrunc(@as(i128, counter) * std.time.ns_per_s, @as(i128, freq)));
    } else {
        @compileError("unsupported monotonic clock for test harness");
    }
}

fn testProgressIntervalNs(is_tty: bool) u64 {
    if (is_tty) return std.time.ns_per_s;

    const interval_ms = build_options.test_progress_interval_ms;
    if (interval_ms == 0) return 0;

    return std.math.mul(u64, interval_ms, std.time.ns_per_ms) catch {
        std.debug.print("invalid -Dtest-progress-interval-ms={d}: value is too large\n", .{interval_ms});
        return 0;
    };
}

fn printPoolProgress(is_tty: bool, completed: usize, total: usize, elapsed_ns: u64) void {
    const wall_s = @as(f64, @floatFromInt(elapsed_ns)) / 1_000_000_000.0;
    if (is_tty) {
        std.debug.print("\r  progress: {d}/{d} done, {d:.1}s elapsed", .{
            completed, total, wall_s,
        });
    } else {
        std.debug.print("  progress: {d}/{d} done, {d:.1}s elapsed\n", .{
            completed, total, wall_s,
        });
    }
}

/// Whether the platform supports `fork` for child process spawning.
pub const has_fork = (builtin.os.tag != .windows);

// POSIX compatibility helpers (removed from std.posix in Zig 0.16)
//
// Many POSIX functions moved out of std.posix into std.c (C bindings) or
// std.os.linux (raw syscalls) in Zig 0.16.  These thin wrappers restore the
// error-union API we relied on previously.

/// stdoutFd: cross-platform stdout file descriptor as a posix.fd_t.
///
/// With link_libc=true, posix.fd_t resolves to std.c.fd_t, which is a HANDLE on
/// Windows and i32 elsewhere. std.posix.STDOUT_FILENO is a comptime_int (1),
/// which works on POSIX but cannot coerce to HANDLE on Windows.
pub fn stdoutFd() posix.fd_t {
    if (builtin.os.tag == .windows) {
        const k32 = struct {
            extern "kernel32" fn GetStdHandle(nStdHandle: u32) callconv(.winapi) ?std.os.windows.HANDLE;
        };
        const STD_OUTPUT_HANDLE: u32 = @bitCast(@as(i32, -11));
        return k32.GetStdHandle(STD_OUTPUT_HANDLE).?;
    }
    return std.posix.STDOUT_FILENO;
}

/// stdinFd: cross-platform stdin file descriptor; see `stdoutFd`.
pub fn stdinFd() posix.fd_t {
    if (builtin.os.tag == .windows) {
        const k32 = struct {
            extern "kernel32" fn GetStdHandle(nStdHandle: u32) callconv(.winapi) ?std.os.windows.HANDLE;
        };
        const STD_INPUT_HANDLE: u32 = @bitCast(@as(i32, -10));
        return k32.GetStdHandle(STD_INPUT_HANDLE).?;
    }
    return std.posix.STDIN_FILENO;
}

/// milliTimestamp: replacement for std.time.milliTimestamp (removed in Zig 0.16).
pub fn milliTimestamp() i64 {
    if (builtin.os.tag == .linux) {
        var ts: std.os.linux.timespec = undefined;
        _ = std.os.linux.clock_gettime(.MONOTONIC, &ts);
        const ns = @as(u64, @intCast(ts.sec)) * 1_000_000_000 + @as(u64, @intCast(ts.nsec));
        return @as(i64, @intCast(ns / 1_000_000));
    }
    if (builtin.os.tag == .windows) {
        const k32 = struct {
            extern "kernel32" fn QueryPerformanceCounter(lpPerformanceCount: *i64) callconv(.winapi) std.os.windows.BOOL;
            extern "kernel32" fn QueryPerformanceFrequency(lpFrequency: *i64) callconv(.winapi) std.os.windows.BOOL;
        };
        var counter: i64 = undefined;
        var freq: i64 = undefined;
        _ = k32.QueryPerformanceCounter(&counter);
        _ = k32.QueryPerformanceFrequency(&freq);
        // counter * 1000 would overflow within ~30 minutes of uptime on a 10MHz QPF;
        // divide freq down first so the multiplication can't blow.
        return @divTrunc(counter, @divTrunc(freq, 1000));
    }
    // POSIX (macOS, BSD, etc.) via libc.
    var ts: std.c.timespec = undefined;
    _ = std.c.clock_gettime(awake_clock_id, &ts);
    return @as(i64, ts.sec) * 1000 + @divTrunc(@as(i64, ts.nsec), 1_000_000);
}

/// macOS `CLOCK_MONOTONIC` runs across suspend; `UPTIME_RAW` matches minici's
/// `std.Io` `.awake` clock.
const awake_clock_id: std.c.CLOCK = if (builtin.os.tag == .macos) .UPTIME_RAW else .MONOTONIC;

/// pipe: returns [2]fd_t or error. Only defined where fork-based pools
/// exist: mingw declares but does not implement pipe, so it must never be
/// referenced on Windows (refAllDecls included).
pub const pipe = if (has_fork) pipePosix else {};

fn pipePosix() error{PipeFailed}![2]posix.fd_t {
    var fds: [2]posix.fd_t = undefined;
    const rc = std.c.pipe(&fds);
    if (rc != 0) return error.PipeFailed;
    return fds;
}

/// close: closes a file descriptor (ignores errors).
pub fn closeFd(fd: posix.fd_t) void {
    _ = std.c.close(fd);
}

/// Mark a file descriptor as close-on-exec so subprocesses do not inherit it.
/// Only defined where fork-based pools exist: fcntl's F constants are absent
/// on Windows, so the body must never be analyzed there (refAllDecls included).
pub const setCloseOnExec = if (has_fork) setCloseOnExecPosix else {};

fn setCloseOnExecPosix(fd: posix.fd_t) void {
    const flags = std.c.fcntl(fd, std.c.F.GETFD);
    if (flags == -1) return;
    _ = std.c.fcntl(fd, std.c.F.SETFD, flags | std.c.FD_CLOEXEC);
}

/// fork: wrapper around std.c.fork that returns pid_t or error. Only defined
/// where fork exists; see setCloseOnExec.
pub const fork = if (has_fork) forkPosix else {};

fn forkPosix() error{ForkFailed}!posix.pid_t {
    const pid = std.c.fork();
    if (pid < 0) return error.ForkFailed;
    return pid;
}

/// Holds the process id and exit status from waitpid.
pub const WaitResult = struct { pid: posix.pid_t, status: u32 };

/// Waits for a child process and returns its pid and raw status. Only defined
/// where fork-based pools exist; see pipe.
pub const waitpid = if (has_fork) waitpidPosix else {};

fn waitpidPosix(pid: posix.pid_t, flags: c_int) WaitResult {
    var status: c_int = 0;
    const result = std.c.waitpid(pid, &status, flags);
    return .{ .pid = result, .status = @bitCast(status) };
}

const ReapResult = struct {
    status: u32,
    /// Peak resident size of the largest process among the reaped child and
    /// the descendants it reaped.
    peak_rss_bytes: u64,
};

/// Waits for `pid` to exit and states how much memory it used.
const reap = if (has_fork) reapPosix else {};

fn reapPosix(pid: posix.pid_t) ReapResult {
    var status: c_int = 0;
    var usage = std.mem.zeroes(posix.rusage);
    while (posix.errno(std.c.wait4(pid, &status, 0, &usage)) == .INTR) {}
    return .{
        .status = @bitCast(status),
        .peak_rss_bytes = host_memory.peakResidentBytes(usage.maxrss),
    };
}

/// posixRead: read from fd, returns bytes read or error.
pub fn posixRead(fd: posix.fd_t, buf: []u8) error{ReadFailed}!usize {
    if (builtin.os.tag == .windows) {
        // See writeAll: fd_t is HANDLE on Windows-libc and std.c.read takes a C fd int,
        // so ReadFile is the only correct path here.
        const k32 = struct {
            extern "kernel32" fn ReadFile(
                hFile: std.os.windows.HANDLE,
                lpBuffer: [*]u8,
                nNumberOfBytesToRead: u32,
                lpNumberOfBytesRead: ?*u32,
                lpOverlapped: ?*anyopaque,
            ) callconv(.winapi) std.os.windows.BOOL;
        };
        const chunk: u32 = @intCast(@min(buf.len, std.math.maxInt(u32)));
        var n_read: u32 = 0;
        if (k32.ReadFile(fd, buf.ptr, chunk, &n_read, null) == .FALSE) {
            // ERROR_BROKEN_PIPE (109) means clean EOF—surface as 0 bytes, not an error.
            const err = std.os.windows.GetLastError();
            if (err == .BROKEN_PIPE) return 0;
            return error.ReadFailed;
        }
        return n_read;
    }
    const rc = std.c.read(fd, buf.ptr, buf.len);
    if (rc < 0) return error.ReadFailed;
    return @intCast(rc);
}

/// posixKill: send signal to pid.
fn posixKill(pid: posix.pid_t, sig: posix.SIG) error{KillFailed}!void {
    const rc = std.c.kill(pid, sig);
    if (rc != 0) return error.KillFailed;
}

/// posixPoll: poll file descriptors.
fn posixPoll(fds: []posix.pollfd, timeout: c_int) error{PollFailed}!usize {
    const rc = std.c.poll(fds.ptr, @intCast(fds.len), timeout);
    if (rc < 0) return error.PollFailed;
    return @intCast(rc);
}

// End POSIX compatibility helpers

// Pipe I/O helpers

/// Write all bytes to fd, looping on partial writes.
pub fn writeAll(fd: posix.fd_t, data: []const u8) void {
    var written: usize = 0;
    if (builtin.os.tag == .windows) {
        // posix.fd_t is a HANDLE on Windows-libc; std.c.write takes a C fd int (not a HANDLE)
        // so calling it with a HANDLE pointer silently writes nothing. Use WriteFile directly.
        const k32 = struct {
            extern "kernel32" fn WriteFile(
                hFile: std.os.windows.HANDLE,
                lpBuffer: [*]const u8,
                nNumberOfBytesToWrite: u32,
                lpNumberOfBytesWritten: ?*u32,
                lpOverlapped: ?*anyopaque,
            ) callconv(.winapi) std.os.windows.BOOL;
        };
        while (written < data.len) {
            const chunk: u32 = @intCast(@min(data.len - written, std.math.maxInt(u32)));
            var n_written: u32 = 0;
            if (k32.WriteFile(fd, data.ptr + written, chunk, &n_written, null) == .FALSE) return;
            if (n_written == 0) return;
            written += n_written;
        }
        return;
    }
    while (written < data.len) {
        const rc = std.c.write(fd, data.ptr + written, data.len - written);
        if (rc < 0) return;
        written += @intCast(rc);
    }
}

/// Write the u32 length prefix that frames one persistent-worker-mode result.
/// The runner's raw serializer must write exactly `payload_len` bytes next;
/// the parent (`ProcessPool.workerThread`) reads the prefix, then that many
/// payload bytes, to frame results sharing the worker's stdout pipe.
pub fn writeFrameHeader(fd: posix.fd_t, payload_len: usize) void {
    const length: u32 = @intCast(payload_len);
    writeAll(fd, std.mem.asBytes(&length));
}

/// Read a string of given length from buffer, advancing offset. Dupe into gpa.
pub fn readStr(buf: []const u8, offset: *usize, len: u32, gpa: Allocator) ?[]const u8 {
    if (len == 0) return null;
    const end = offset.* + len;
    if (end > buf.len) return null;
    const slice = buf[offset.*..end];
    offset.* = end;
    return gpa.dupe(u8, slice) catch null;
}

// Timing statistics

/// Aggregated timing statistics for a set of measurements.
pub const TimingStats = struct {
    min: u64,
    max: u64,
    mean: u64,
    median: u64,
    std_dev: u64,
    p95: u64,
    total: u64,
    count: usize,
};

/// Compute min, max, mean, median, stddev, p95, and total from a slice of nanosecond values.
pub fn computeTimingStats(values: []u64) ?TimingStats {
    if (values.len == 0) return null;

    std.mem.sort(u64, values, {}, struct {
        fn lessThan(_: void, a: u64, b: u64) bool {
            return a < b;
        }
    }.lessThan);

    var total: u128 = 0;
    for (values) |v| total += v;

    const mean: u64 = @intCast(total / values.len);
    const median = values[values.len / 2];
    const p95_idx = @min(values.len - 1, (values.len * 95 + 99) / 100);
    const p95 = values[p95_idx];

    var sum_sq_diff: f64 = 0;
    for (values) |v| {
        const diff = @as(f64, @floatFromInt(v)) - @as(f64, @floatFromInt(mean));
        sum_sq_diff += diff * diff;
    }
    const variance = sum_sq_diff / @as(f64, @floatFromInt(values.len));
    const std_dev: u64 = @intFromFloat(@sqrt(variance));

    return .{
        .min = values[0],
        .max = values[values.len - 1],
        .mean = mean,
        .median = median,
        .std_dev = std_dev,
        .p95 = p95,
        .total = @intCast(@min(total, std.math.maxInt(u64))),
        .count = values.len,
    };
}

/// Convert nanoseconds to milliseconds.
pub fn nsToMs(ns: u64) f64 {
    return @as(f64, @floatFromInt(ns)) / 1_000_000.0;
}

/// Print a single row of timing statistics, or dashes if no data is available.
pub fn printStatsRow(label: []const u8, stats: ?TimingStats) void {
    if (stats) |s| {
        std.debug.print("  {s:<8} {d:>8.1} {d:>8.1} {d:>8.1} {d:>8.1} {d:>8.1} {d:>8.1} {d:>8.1}   {d:>3}\n", .{
            label,
            nsToMs(s.min),
            nsToMs(s.max),
            nsToMs(s.mean),
            nsToMs(s.median),
            nsToMs(s.std_dev),
            nsToMs(s.p95),
            nsToMs(s.total),
            s.count,
        });
    }
}

/// Print the header row for timing statistics output.
pub fn printStatsHeader() void {
    std.debug.print("  {s:<8} {s:>8} {s:>8} {s:>8} {s:>8} {s:>8} {s:>8} {s:>8}   {s:>3}\n", .{
        "Phase", "Min", "Max", "Mean", "Median", "StdDev", "P95", "Total", "N",
    });
    std.debug.print("  {s:-<8} {s:->8} {s:->8} {s:->8} {s:->8} {s:->8} {s:->8} {s:->8}   {s:->3}\n", .{
        "", "", "", "", "", "", "", "", "",
    });
}

/// Print the N slowest tests by duration. Caller provides a getName callback
/// to extract the display name from the test spec.
pub fn printSlowestN(
    comptime Spec: type,
    specs: []const Spec,
    durations: []const u64,
    n: usize,
    gpa: Allocator,
    comptime getName: fn (Spec) []const u8,
) void {
    const TopEntry = struct {
        idx: usize,
        duration_ns: u64,
    };
    var top_buf: std.ArrayListUnmanaged(TopEntry) = .empty;
    defer top_buf.deinit(gpa);
    for (durations, 0..) |d, i| {
        if (d > 0) {
            top_buf.append(gpa, .{ .idx = i, .duration_ns = d }) catch continue;
        }
    }
    std.mem.sort(TopEntry, top_buf.items, {}, struct {
        fn lessThan(_: void, a: TopEntry, b: TopEntry) bool {
            return a.duration_ns > b.duration_ns; // descending
        }
    }.lessThan);

    const show_count = @min(n, top_buf.items.len);
    if (show_count > 0) {
        std.debug.print("\n  Slowest {d} tests:\n", .{show_count});
        for (top_buf.items[0..show_count], 1..) |entry, rank| {
            const ms = nsToMs(entry.duration_ns);
            std.debug.print("    {d}. {s}  ({d:.1}ms)\n", .{ rank, getName(specs[entry.idx]), ms });
        }
    }
}

// CLI argument parsing

/// Common CLI arguments shared across parallel test runners.
pub const StandardArgs = struct {
    filters: []const []const u8 = &.{},
    max_threads: ?usize = null,
    timeout_ms: u64 = 120_000,
    timeout_provided: bool = false,
    verbose: bool = false,
    include_llvm: bool = false,
    help_requested: bool = false,
    stats_json_path: ?[]const u8 = null,
    /// When set, the runner runs a single test (by index after filters) and
    /// serializes its result to stdout. Used by the Windows Child-based
    /// parallel executor in `ProcessPool.runChildPool` for Phase-2 retry.
    worker_index: ?usize = null,
    /// When set alongside `worker_index`, restrict the run to a single named
    /// backend within that test. The runner interprets this string.
    worker_backend: ?[]const u8 = null,
    /// Persistent worker mode: the runner reads test indices from stdin (one
    /// decimal per line), runs each, writes a u32-length-prefixed serialized
    /// result to stdout, and loops until stdin EOFs. Used by the Windows
    /// Child-based executor to amortize process-boot cost across many tests.
    worker_stream: bool = false,
    /// Remaining positional args (runner-specific)
    positional: []const []const u8 = &.{},
    /// Forked-child debugging aids; see `ChildDebugOptions`.
    child_debug: ChildDebugOptions = .{},
};

/// Opt-in aids for hunting bugs inside the forked test children. All of them
/// are off by default and cost nothing then.
pub const ChildDebugOptions = struct {
    /// Fail one allocation in every child: the Nth request (counting
    /// allocations and growing resizes from the first one the child makes),
    /// or a random one per child. Each child logs the index it was given, so a
    /// crash found with `.random` is reproduced by rerunning that test with
    /// `.{ .index = N }`.
    fail_alloc: ?FailAlloc = null,
    /// Give each child a `std.heap.DebugAllocator` instead of
    /// `std.heap.smp_allocator`, with `SingleThreadArena.pass_through` set so
    /// every free reaches it. Double and invalid frees are then reported with
    /// their traces (traces need `-Ddebug-gpa-traces=true`). Leaks are not:
    /// the child exits without tearing the allocator down, since runners leave
    /// test results and other per-test memory for process exit to reclaim.
    debug_allocator: bool = false,
    /// Write each child's stderr to `<dir>/child_<index>.log`, headed by the
    /// test's name, instead of interleaving every child on the runner's stderr.
    child_log_dir: ?[]const u8 = null,
    /// On a segfault or bus error, print the child's pid and sleep forever
    /// instead of dying, and allow any process to ptrace it, so a debugger can
    /// attach to the crashed state. Linux only; ignored elsewhere.
    freeze_on_crash: bool = false,

    pub const FailAlloc = union(enum) {
        index: usize,
        random,
    };
};

/// Aggregate status counts for one harness run.
pub const StatsSummary = struct {
    total: usize = 0,
    passed: usize = 0,
    failed: usize = 0,
    skipped: usize = 0,
    crashed: usize = 0,
    timed_out: usize = 0,
};

/// Extra key/value detail attached to one stats event.
pub const StatsData = struct {
    key: []const u8,
    value: []const u8,
};

/// Completed timing span emitted by a runner.
pub const StatsEvent = struct {
    id: []const u8,
    parent_id: ?[]const u8 = null,
    kind: []const u8,
    name: []const u8,
    status: []const u8,
    start_ns: u64,
    end_ns: u64,
    worker_index: ?usize = null,
    peak_rss_bytes: ?u64 = null,
    data: []const StatsData = &.{},

    /// Returns the non-negative event duration in nanoseconds.
    pub fn durationNs(self: StatsEvent) u64 {
        return self.end_ns -| self.start_ns;
    }
};

/// Top-level stats payload written by one runner.
pub const RunnerStats = struct {
    runner: []const u8,
    summary: StatsSummary,
    events: []const StatsEvent,
};

/// Parent-recorded execution span for one process-pool test.
pub const PoolSpan = struct {
    test_index: usize,
    worker_index: usize,
    start_ns: u64,
    end_ns: u64,
    /// Peak resident size of the test's largest process. A persistent Windows
    /// worker states it only for a test that raised the worker's own peak.
    peak_rss_bytes: ?u64 = null,

    pub fn durationNs(self: PoolSpan) u64 {
        return self.end_ns -| self.start_ns;
    }
};

/// Returns true when a stats status should be treated as failure detail.
pub fn statusIsFailure(status: []const u8) bool {
    return !std.mem.eql(u8, status, "pass") and
        !std.mem.eql(u8, status, "passed") and
        !std.mem.eql(u8, status, "skip") and
        !std.mem.eql(u8, status, "skipped");
}

/// Returns true when a worker argv flag consumes the following value.
pub fn workerTemplateArgConsumesValue(arg: []const u8) bool {
    return std.mem.eql(u8, arg, "--worker") or
        std.mem.eql(u8, arg, "--worker-backend") or
        std.mem.eql(u8, arg, "--stats-json");
}

/// Returns true when a worker argv flag should be removed by itself.
pub fn workerTemplateDropsFlag(arg: []const u8) bool {
    return std.mem.eql(u8, arg, "--worker-stream");
}

/// Errors from `buildWorkerArgvTemplate`.
pub const WorkerArgvError = Allocator.Error || std.process.ExecutablePathError || std.process.Args.ToSliceError;

/// Build the argv template the Windows Child-based executor uses to re-invoke
/// the current binary as a worker: the executable path followed by every
/// original argument except per-worker flags (`--worker N`,
/// `--worker-backend NAME`, `--stats-json PATH`) and the `--worker-stream`
/// mode flag, which the pool appends itself. Selection flags (filters,
/// suites, positionals) survive so parent and worker derive identical spec
/// lists and protocol indices stay aligned. On POSIX the template is unused
/// (children fork in place); build it unconditionally for a uniform call site.
pub fn buildWorkerArgvTemplate(io: std.Io, arena: Allocator, process_args: std.process.Args) WorkerArgvError![]const []const u8 {
    var self_path_buf: [std.fs.max_path_bytes]u8 = undefined;
    const self_path_len = try std.process.executablePath(io, &self_path_buf);
    const self_path = try arena.dupe(u8, self_path_buf[0..self_path_len]);

    const raw = try process_args.toSlice(arena);
    const original_args: []const []const u8 = @ptrCast(raw);

    var argv: std.ArrayListUnmanaged([]const u8) = .empty;
    try argv.append(arena, self_path);

    var i: usize = 1;
    while (i < original_args.len) : (i += 1) {
        const arg = original_args[i];
        if (workerTemplateArgConsumesValue(arg)) {
            i += 1;
            continue;
        }
        if (workerTemplateDropsFlag(arg)) continue;
        try argv.append(arena, arg);
    }

    return try argv.toOwnedSlice(arena);
}

/// Writes a self-contained runner stats JSON file.
pub fn writeRunnerStatsJson(
    allocator: Allocator,
    io: std.Io,
    path: []const u8,
    stats: RunnerStats,
) !void {
    if (std.fs.path.dirname(path)) |dir| {
        std.Io.Dir.cwd().access(io, dir, .{}) catch |err| switch (err) {
            error.FileNotFound => try std.Io.Dir.cwd().createDirPath(io, dir),
            error.PermissionDenied,
            error.SystemResources,
            error.Unexpected,
            error.InputOutput,
            error.AccessDenied,
            error.FileBusy,
            error.Canceled,
            error.SymLinkLoop,
            error.ReadOnlyFileSystem,
            error.NameTooLong,
            error.BadPathName,
            => return err,
        };
    }

    var out = std.ArrayList(u8).empty;
    defer out.deinit(allocator);

    try out.appendSlice(allocator, "{\n  \"schema_version\": 1,\n  \"runner\": ");
    try appendJsonString(&out, allocator, stats.runner);
    try out.appendSlice(allocator, ",\n  \"summary\": {");
    try appendSummaryField(&out, allocator, "total", stats.summary.total, true);
    try appendSummaryField(&out, allocator, "passed", stats.summary.passed, false);
    try appendSummaryField(&out, allocator, "failed", stats.summary.failed, false);
    try appendSummaryField(&out, allocator, "skipped", stats.summary.skipped, false);
    try appendSummaryField(&out, allocator, "crashed", stats.summary.crashed, false);
    try appendSummaryField(&out, allocator, "timed_out", stats.summary.timed_out, false);
    try out.appendSlice(allocator, "\n  },\n  \"events\": [\n");

    for (stats.events, 0..) |event, i| {
        if (i > 0) try out.appendSlice(allocator, ",\n");
        try out.appendSlice(allocator, "    {\n      \"id\": ");
        try appendJsonString(&out, allocator, event.id);
        try out.appendSlice(allocator, ",\n      \"parent_id\": ");
        if (event.parent_id) |parent_id| {
            try appendJsonString(&out, allocator, parent_id);
        } else {
            try out.appendSlice(allocator, "null");
        }
        try out.appendSlice(allocator, ",\n      \"kind\": ");
        try appendJsonString(&out, allocator, event.kind);
        try out.appendSlice(allocator, ",\n      \"name\": ");
        try appendJsonString(&out, allocator, event.name);
        try out.appendSlice(allocator, ",\n      \"status\": ");
        try appendJsonString(&out, allocator, event.status);
        try appendNumberField(&out, allocator, "start_ns", event.start_ns);
        try appendNumberField(&out, allocator, "end_ns", event.end_ns);
        try appendNumberField(&out, allocator, "duration_ns", event.durationNs());
        if (event.worker_index) |worker_index| {
            try appendNumberField(&out, allocator, "worker_index", @intCast(worker_index));
        }
        if (event.peak_rss_bytes) |peak_rss_bytes| {
            try appendNumberField(&out, allocator, "peak_rss_bytes", peak_rss_bytes);
        }
        if (event.data.len > 0) {
            try out.appendSlice(allocator, ",\n      \"data\": {");
            for (event.data, 0..) |data, data_i| {
                if (data_i > 0) try out.appendSlice(allocator, ",");
                try out.appendSlice(allocator, "\n        ");
                try appendJsonString(&out, allocator, data.key);
                try out.appendSlice(allocator, ": ");
                try appendJsonString(&out, allocator, data.value);
            }
            try out.appendSlice(allocator, "\n      }");
        }
        try out.appendSlice(allocator, "\n    }");
    }

    try out.appendSlice(allocator, "\n  ]\n}\n");

    var file = try std.Io.Dir.cwd().createFile(io, path, .{});
    defer file.close(io);
    try file.writeStreamingAll(io, out.items);
}

fn appendSummaryField(out: *std.ArrayList(u8), allocator: Allocator, name: []const u8, value: usize, first: bool) !void {
    if (!first) try out.appendSlice(allocator, ",");
    try out.appendSlice(allocator, "\n    ");
    try appendJsonString(out, allocator, name);
    try out.appendSlice(allocator, ": ");
    try appendU64(out, allocator, @intCast(value));
}

fn appendNumberField(out: *std.ArrayList(u8), allocator: Allocator, name: []const u8, value: u64) !void {
    try out.appendSlice(allocator, ",\n      ");
    try appendJsonString(out, allocator, name);
    try out.appendSlice(allocator, ": ");
    try appendU64(out, allocator, value);
}

fn appendU64(out: *std.ArrayList(u8), allocator: Allocator, value: u64) !void {
    const text = try std.fmt.allocPrint(allocator, "{d}", .{value});
    defer allocator.free(text);
    try out.appendSlice(allocator, text);
}

fn appendJsonString(out: *std.ArrayList(u8), allocator: Allocator, value: []const u8) !void {
    try out.append(allocator, '"');
    for (value) |byte| {
        switch (byte) {
            '"' => try out.appendSlice(allocator, "\\\""),
            '\\' => try out.appendSlice(allocator, "\\\\"),
            '\n' => try out.appendSlice(allocator, "\\n"),
            '\r' => try out.appendSlice(allocator, "\\r"),
            '\t' => try out.appendSlice(allocator, "\\t"),
            0x08 => try out.appendSlice(allocator, "\\b"),
            0x0c => try out.appendSlice(allocator, "\\f"),
            else => {
                if (byte < 0x20) {
                    const escaped = try std.fmt.allocPrint(allocator, "\\u{x:0>4}", .{byte});
                    defer allocator.free(escaped);
                    try out.appendSlice(allocator, escaped);
                } else {
                    try out.append(allocator, byte);
                }
            },
        }
    }
    try out.append(allocator, '"');
}

/// Parse standard harness flags from an argv-style slice.
pub fn parseStandardArgsFromSlice(raw_args: []const []const u8, allocator: Allocator) !StandardArgs {
    var filters: std.ArrayListUnmanaged([]const u8) = .empty;
    var positional: std.ArrayListUnmanaged([]const u8) = .empty;
    var args = StandardArgs{};

    // Skip argv[0] (program name)
    var i: usize = 1;
    while (i < raw_args.len) : (i += 1) {
        const arg = raw_args[i];
        if (std.mem.eql(u8, arg, "--filter") or std.mem.eql(u8, arg, "--test-filter")) {
            i += 1;
            if (i < raw_args.len) try filters.append(allocator, raw_args[i]);
        } else if (std.mem.startsWith(u8, arg, "--test-filter=")) {
            try filters.append(allocator, arg["--test-filter=".len..]);
        } else if (std.mem.eql(u8, arg, "--verbose")) {
            args.verbose = true;
        } else if (std.mem.eql(u8, arg, "--llvm") or std.mem.eql(u8, arg, "--include-llvm")) {
            args.include_llvm = true;
        } else if (std.mem.eql(u8, arg, "--threads")) {
            i += 1;
            if (i < raw_args.len) {
                const parsed = std.fmt.parseInt(usize, raw_args[i], 10) catch null;
                args.max_threads = if (parsed) |value|
                    if (value > 0) value else null
                else
                    null;
            }
        } else if (std.mem.eql(u8, arg, "--timeout")) {
            i += 1;
            if (i < raw_args.len) {
                args.timeout_provided = true;
                args.timeout_ms = std.fmt.parseInt(u64, raw_args[i], 10) catch 120_000;
            }
        } else if (std.mem.eql(u8, arg, "--worker")) {
            i += 1;
            if (i < raw_args.len) {
                args.worker_index = std.fmt.parseInt(usize, raw_args[i], 10) catch null;
            }
        } else if (std.mem.eql(u8, arg, "--worker-backend")) {
            i += 1;
            if (i < raw_args.len) {
                args.worker_backend = raw_args[i];
            }
        } else if (std.mem.eql(u8, arg, "--worker-stream")) {
            args.worker_stream = true;
        } else if (std.mem.eql(u8, arg, "--stats-json")) {
            i += 1;
            if (i < raw_args.len) {
                args.stats_json_path = raw_args[i];
            }
        } else if (std.mem.eql(u8, arg, "--fail-alloc")) {
            i += 1;
            if (i < raw_args.len) {
                args.child_debug.fail_alloc = if (std.mem.eql(u8, raw_args[i], "random"))
                    .random
                else
                    .{ .index = try std.fmt.parseInt(usize, raw_args[i], 10) };
            }
        } else if (std.mem.eql(u8, arg, "--debug-allocator")) {
            args.child_debug.debug_allocator = true;
        } else if (std.mem.eql(u8, arg, "--child-log-dir")) {
            i += 1;
            if (i < raw_args.len) args.child_debug.child_log_dir = raw_args[i];
        } else if (std.mem.eql(u8, arg, "--freeze-on-crash")) {
            args.child_debug.freeze_on_crash = true;
        } else if (std.mem.eql(u8, arg, "--help") or std.mem.eql(u8, arg, "-h")) {
            args.help_requested = true;
        } else if (!std.mem.startsWith(u8, arg, "--")) {
            try positional.append(allocator, arg);
        }
    }

    args.filters = try filters.toOwnedSlice(allocator);
    args.positional = try positional.toOwnedSlice(allocator);
    return args;
}

/// Parse standard harness flags from argv.
pub fn parseStandardArgs(allocator: Allocator, process_args: std.process.Args) !StandardArgs {
    const raw_args = try process_args.toSlice(allocator);
    // Don't free—we reference slices from it.
    // Cast from []const [:0]const u8 to []const []const u8.
    const raw_args_plain: []const []const u8 = @ptrCast(raw_args);
    return parseStandardArgsFromSlice(raw_args_plain, allocator);
}

test "timestamp helpers read the same clock as each other" {
    // Deadlines mix both helpers, so they have to agree on what "now" means.
    const ms = milliTimestamp();
    const ns_as_ms: i64 = @intCast(monotonicNs() / std.time.ns_per_ms);
    try std.testing.expect(@abs(ns_as_ms - ms) < 1000);
}

test "harness clock excludes time the machine spent suspended" {
    // `.awake` is the clock minici measures its steps with; `.boot` keeps
    // running while the machine is suspended.
    const awake_ms = std.Io.Clock.awake.now(std.testing.io).toMilliseconds();
    const boot_ms = std.Io.Clock.boot.now(std.testing.io).toMilliseconds();

    const now = milliTimestamp();
    try std.testing.expect(@abs(now - awake_ms) < 1000);

    // Only distinguishable once the machine has been suspended since boot.
    if (boot_ms - awake_ms > 2000) {
        try std.testing.expect(now < boot_ms - 1000);
    }
}

test "parseStandardArgsFromSlice preserves help and explicit timeout" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();

    const args = try parseStandardArgsFromSlice(&.{
        "runner",
        "--help",
        "--timeout",
        "60000",
    }, arena.allocator());

    try std.testing.expect(args.help_requested);
    try std.testing.expect(args.timeout_provided);
    try std.testing.expectEqual(@as(u64, 60_000), args.timeout_ms);
}

test "parseStandardArgsFromSlice treats threads zero as default and keeps repeatable filters" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();

    const args = try parseStandardArgsFromSlice(&.{
        "runner",
        "roc-binary",
        "--threads",
        "0",
        "--filter",
        "alpha",
        "--test-filter",
        "beta",
        "--test-filter=gamma",
    }, arena.allocator());

    try std.testing.expect(args.max_threads == null);
    try std.testing.expectEqual(@as(usize, 3), args.filters.len);
    try std.testing.expectEqualStrings("alpha", args.filters[0]);
    try std.testing.expectEqualStrings("beta", args.filters[1]);
    try std.testing.expectEqualStrings("gamma", args.filters[2]);
    try std.testing.expectEqual(@as(usize, 1), args.positional.len);
    try std.testing.expectEqualStrings("roc-binary", args.positional[0]);
}

test "parseStandardArgsFromSlice parses llvm aliases" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();

    const args = try parseStandardArgsFromSlice(&.{
        "runner",
        "--include-llvm",
    }, arena.allocator());

    try std.testing.expect(args.include_llvm);
    try std.testing.expectEqual(@as(usize, 0), args.positional.len);
}

test "parseStandardArgsFromSlice parses the child debugging aids" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const args = try parseStandardArgsFromSlice(&.{
        "runner",
        "--fail-alloc",
        "78",
        "--debug-allocator",
        "--child-log-dir",
        "/tmp/child-logs",
        "--freeze-on-crash",
    }, arena.allocator());
    try std.testing.expectEqual(ChildDebugOptions.FailAlloc{ .index = 78 }, args.child_debug.fail_alloc.?);
    try std.testing.expect(args.child_debug.debug_allocator);
    try std.testing.expectEqualStrings("/tmp/child-logs", args.child_debug.child_log_dir.?);
    try std.testing.expect(args.child_debug.freeze_on_crash);

    const random = try parseStandardArgsFromSlice(&.{ "runner", "--fail-alloc", "random" }, arena.allocator());
    try std.testing.expectEqual(ChildDebugOptions.FailAlloc.random, random.child_debug.fail_alloc.?);

    const none = try parseStandardArgsFromSlice(&.{"runner"}, arena.allocator());
    try std.testing.expectEqual(ChildDebugOptions{}, none.child_debug);
}

test "parseStandardArgsFromSlice parses --worker and --worker-backend without polluting positional" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();

    const args = try parseStandardArgsFromSlice(&.{
        "runner",
        "roc-binary",
        "--worker",
        "7",
        "--worker-backend",
        "dev",
    }, arena.allocator());

    try std.testing.expectEqual(@as(?usize, 7), args.worker_index);
    try std.testing.expect(args.worker_backend != null);
    try std.testing.expectEqualStrings("dev", args.worker_backend.?);
    try std.testing.expectEqual(@as(usize, 1), args.positional.len);
    try std.testing.expectEqualStrings("roc-binary", args.positional[0]);
}

test "parseStandardArgsFromSlice parses stats flags without polluting positional" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();

    const args = try parseStandardArgsFromSlice(&.{
        "runner",
        "roc-binary",
        "--stats-json",
        "zig-out/minici/raw/eval.json",
    }, arena.allocator());

    try std.testing.expect(args.stats_json_path != null);
    try std.testing.expectEqualStrings("zig-out/minici/raw/eval.json", args.stats_json_path.?);
    try std.testing.expectEqual(@as(usize, 1), args.positional.len);
    try std.testing.expectEqualStrings("roc-binary", args.positional[0]);
}

test "worker template strips stats and worker flags" {
    try std.testing.expect(workerTemplateArgConsumesValue("--worker"));
    try std.testing.expect(workerTemplateArgConsumesValue("--worker-backend"));
    try std.testing.expect(workerTemplateArgConsumesValue("--stats-json"));
    try std.testing.expect(workerTemplateDropsFlag("--worker-stream"));
    try std.testing.expect(!workerTemplateArgConsumesValue("--filter"));
}

/// Print the N tests whose processes peaked at the most memory. Caller
/// provides a getName callback to extract the display name from the spec.
pub fn printLargestN(
    comptime Spec: type,
    specs: []const Spec,
    spans: []const ?PoolSpan,
    n: usize,
    gpa: Allocator,
    comptime getName: fn (Spec) []const u8,
) Allocator.Error!void {
    const Entry = struct {
        name: []const u8,
        peak_rss_bytes: u64,

        fn largerThan(_: void, a: @This(), b: @This()) bool {
            return a.peak_rss_bytes > b.peak_rss_bytes;
        }
    };
    var entries: std.ArrayListUnmanaged(Entry) = .empty;
    defer entries.deinit(gpa);
    for (specs, spans) |spec, maybe_span| {
        const span = maybe_span orelse continue;
        const peak_rss_bytes = span.peak_rss_bytes orelse continue;
        try entries.append(gpa, .{ .name = getName(spec), .peak_rss_bytes = peak_rss_bytes });
    }
    if (entries.items.len == 0) return;
    std.mem.sort(Entry, entries.items, {}, Entry.largerThan);

    std.debug.print("\n  Largest test processes (peak RSS):\n", .{});
    for (entries.items[0..@min(n, entries.items.len)], 1..) |entry, position| {
        std.debug.print("    {d}. {s}  ({d} MiB)\n", .{ position, entry.name, entry.peak_rss_bytes / host_memory.mib });
    }
}

// Process pool (comptime-generic)

/// Memory a pool leaves available for the growth of everything on the host
/// other than its tests: the operating system, the CI runner's own agent, and
/// the programs that started the pool.
const host_memory_reserve: u64 = 1 * host_memory.gib;

/// How often a pool with a memory budget reads its children's memory use.
const memory_check_interval_ms = 250;

/// Why a pool failed a test over memory, and the numbers behind it.
pub const MemoryFailure = struct {
    reason: enum {
        /// One of the test's processes went over the pool's budget.
        over_budget,
        /// Something other than the pool killed the test outright, which is
        /// what the kernel does to a process when the host runs out of memory.
        killed_by_host,
    },
    peak_rss_bytes: u64,
    budget_bytes: u64,

    /// Writes the failure as one line of report text.
    pub fn format(self: MemoryFailure, writer: *std.Io.Writer) std.Io.Writer.Error!void {
        const peak_mib = self.peak_rss_bytes / host_memory.mib;
        const budget_mib = self.budget_bytes / host_memory.mib;
        switch (self.reason) {
            .over_budget => try writer.print(
                "over the memory budget: its largest process reached a peak RSS of {d} MiB, and the budget is {d} MiB",
                .{ peak_mib, budget_mib },
            ),
            .killed_by_host => try writer.print(
                "killed by SIGKILL from outside the test pool, as when the host runs out of memory; its largest process reached a peak RSS of {d} MiB (budget {d} MiB)",
                .{ peak_mib, budget_mib },
            ),
        }
    }
};

/// Frees each allocation when the test frees it, and every one still live when
/// `reclaim` is called. A process that runs many tests gives each of them this
/// allocator, so that a test holds only the memory it has not freed, as it does
/// in a process of its own, and leaves nothing behind for the next test.
///
/// One thread at a time may use it.
const ReclaimingAllocator = struct {
    child_allocator: Allocator,
    /// The `Header` of every live allocation.
    live: std.DoublyLinkedList = .{},

    /// Sits right before the bytes the test was given.
    const Header = struct {
        node: std.DoublyLinkedList.Node = .{},
        /// The length the test asked for.
        len: usize,
        alignment: Alignment,
    };

    const Alignment = std.mem.Alignment;

    fn allocator(self: *ReclaimingAllocator) Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    /// Free every allocation the test has not freed.
    fn reclaim(self: *ReclaimingAllocator) void {
        while (self.live.popFirst()) |node| {
            const header: *Header = @fieldParentPtr("node", node);
            const bytes = @as([*]u8, @ptrCast(header)) + @sizeOf(Header);
            self.child_allocator.rawFree(
                block(bytes[0..header.len], header.alignment),
                blockAlignment(header.alignment),
                @returnAddress(),
            );
        }
    }

    /// Bytes from the start of a block to the test's bytes, which leaves room
    /// for the header and keeps the test's alignment.
    fn prefixLen(alignment: Alignment) usize {
        return blockAlignment(alignment).forward(@sizeOf(Header));
    }

    fn blockAlignment(alignment: Alignment) Alignment {
        return alignment.max(.of(Header));
    }

    fn headerOf(bytes: [*]u8) *Header {
        return @ptrCast(@alignCast(bytes - @sizeOf(Header)));
    }

    /// The whole block of the child allocator that holds `memory`.
    fn block(memory: []u8, alignment: Alignment) []u8 {
        const prefix_len = prefixLen(alignment);
        return (memory.ptr - prefix_len)[0 .. prefix_len + memory.len];
    }

    /// Write the header of the block at `base` and list it as live.
    fn track(self: *ReclaimingAllocator, base: [*]u8, len: usize, alignment: Alignment) [*]u8 {
        const bytes = base + prefixLen(alignment);
        const header = headerOf(bytes);
        header.* = .{ .len = len, .alignment = alignment };
        self.live.append(&header.node);
        return bytes;
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: Alignment, ret_addr: usize) ?[*]u8 {
        const self: *ReclaimingAllocator = @ptrCast(@alignCast(ctx));
        const block_len = std.math.add(usize, prefixLen(alignment), len) catch return null;
        const base = self.child_allocator.rawAlloc(block_len, blockAlignment(alignment), ret_addr) orelse return null;
        return self.track(base, len, alignment);
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *ReclaimingAllocator = @ptrCast(@alignCast(ctx));
        const block_len = std.math.add(usize, prefixLen(alignment), new_len) catch return false;
        if (!self.child_allocator.rawResize(block(memory, alignment), blockAlignment(alignment), block_len, ret_addr)) return false;
        headerOf(memory.ptr).len = new_len;
        return true;
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *ReclaimingAllocator = @ptrCast(@alignCast(ctx));
        const block_len = std.math.add(usize, prefixLen(alignment), new_len) catch return null;
        // The header may move with the block, so it is off the list meanwhile.
        const header = headerOf(memory.ptr);
        self.live.remove(&header.node);
        const base = self.child_allocator.rawRemap(block(memory, alignment), blockAlignment(alignment), block_len, ret_addr) orelse {
            self.live.append(&header.node);
            return null;
        };
        return self.track(base, new_len, alignment);
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: Alignment, ret_addr: usize) void {
        const self: *ReclaimingAllocator = @ptrCast(@alignCast(ctx));
        self.live.remove(&headerOf(memory.ptr).node);
        self.child_allocator.rawFree(block(memory, alignment), blockAlignment(alignment), ret_addr);
    }
};

test "memory a test frees is reusable within that test" {
    // Room for one of the blocks below at a time.
    var buffer: [1024]u8 align(64) = undefined;
    var fixed = std.heap.FixedBufferAllocator.init(&buffer);
    var test_memory: ReclaimingAllocator = .{ .child_allocator = fixed.allocator() };
    const gpa = test_memory.allocator();
    for (0..100) |_| {
        const bytes = try gpa.alloc(u8, 700);
        gpa.free(bytes);
    }
    try std.testing.expectEqual(@as(usize, 0), fixed.end_index);
}

test "memory a test leaves unfreed is reclaimed" {
    // `std.testing.allocator` reports any allocation that is still live, and
    // any free whose length or alignment differs from the allocation's.
    var test_memory: ReclaimingAllocator = .{ .child_allocator = std.testing.allocator };
    const gpa = test_memory.allocator();
    for (0..3) |_| {
        const aligned = try gpa.alignedAlloc(u8, .@"64", 100);
        try std.testing.expect(std.mem.isAligned(@intFromPtr(aligned.ptr), 64));
        _ = try gpa.alloc(u8, 1);
        const freed = try gpa.alloc(u64, 10);

        var grown: std.ArrayList(u32) = .empty;
        for (0..5000) |i| try grown.append(gpa, @intCast(i));
        for (grown.items, 0..) |item, i| try std.testing.expectEqual(i, item);
        grown.shrinkAndFree(gpa, 10);

        gpa.free(freed);
        test_memory.reclaim();
        try std.testing.expectEqual(@as(?*std.DoublyLinkedList.Node, null), test_memory.live.first);
    }
}

/// Configuration for the process pool. The runner provides type-specific
/// callbacks for test execution, serialization, and deserialization.
pub fn PoolConfig(comptime Spec: type, comptime Result: type) type {
    return struct {
        /// Run one test in the forked child, with the same timeout budget
        /// enforced by the parent watchdog. The test may leave memory
        /// unfreed; the pool reclaims it once the result is serialized. The
        /// forked child and the one-shot worker pass `std.heap.smp_allocator`
        /// and reclaim by exiting; the persistent worker and the sequential
        /// fallback, which run many tests in one process, pass a
        /// `ReclaimingAllocator` over it. Either way a test's frees take
        /// effect at once, so its memory use is what it holds, on every host.
        runTest: *const fn (std.Io, Allocator, Spec, u64) Result,
        /// Serialize a result to the pipe fd.
        ///
        /// TODO(follow-up PR): unify `serialize` and `serializeStreamed` into
        /// one buffer-building serializer
        /// (`fn (*std.ArrayListUnmanaged(u8), Allocator, Result) void`) and
        /// have the pool write the buffer raw (fork pipe / one-shot worker)
        /// or behind a `writeFrameHeader` prefix (persistent worker). Every
        /// runner currently carries both variants of the same wire format.
        /// Deliberately NOT unified in this PR: doing so rewrites the POSIX
        /// fork-path serializers of every Unix runner at the same time as the
        /// Windows worker-pool change, which would make it hard to attribute
        /// any performance shift to one change or the other.
        serialize: *const fn (posix.fd_t, Result) void,
        /// Streamed variant of `serialize` for persistent worker mode: writes
        /// the same wire bytes behind a u32 length prefix (`writeFrameHeader`)
        /// so many results can share a worker's stdout pipe. Called by
        /// `runWorkerMode` under `--worker-stream`. See the unification TODO
        /// on `serialize`.
        serializeStreamed: *const fn (posix.fd_t, Result) void,
        /// Deserialize a result from the accumulated pipe buffer.
        deserialize: *const fn ([]const u8, Allocator) ?Result,
        /// Default result for crash/timeout (before deserialization).
        default_result: Result,
        /// Result to use for timeout.
        timeout_result: Result,
        /// Stabilize any arena-owned data for the no-fork sequential fallback.
        stabilizeResult: *const fn (Allocator, Result) Result,
        /// Extract test name from spec (for timeout messages).
        getName: *const fn (Spec) []const u8,
        /// Override the parent watchdog and child-visible timeout for one spec.
        getTimeoutMs: ?*const fn (Spec, u64) u64 = null,
        /// Index in the complete runner case list when this pool receives a
        /// slice of that list. Re-executed workers reconstruct the full list.
        getWorkerIndex: ?*const fn (Spec) usize = null,
        /// Use setsid() + kill(-pid) for process group cleanup.
        /// Enable when children spawn subprocesses (e.g., roc build).
        use_process_groups: bool = false,
        /// Extra parent-watchdog time after the child-visible timeout budget.
        /// Runners that enforce finer-grained timeouts inside the child use
        /// this to let the child serialize its attributed timeout result.
        timeout_report_grace_ms: u64 = 0,
        /// On Windows, reuse child runner processes across tests. Disable this
        /// for runners whose tests need a fresh runner process per spec, so
        /// each logical test has one process boundary and one result frame.
        windows_persistent_workers: bool = true,
        /// How much memory each test may use. The pool runs only as many tests
        /// at once as fit in the host's memory at this budget, and fails a
        /// test that goes over it by name. Without a budget, only the CPU
        /// count limits how many tests run at once.
        memory_budget: ?struct {
            /// The most any one process of the given test may hold resident.
            /// A persistent Windows worker keeps its peak from one test to the
            /// next, so tests with different budgets need separate pool runs.
            processBytes: *const fn (Spec) u64,
            /// How many processes of one test can hold that much at once. A
            /// Windows worker does all of a test's work in one process, so its
            /// budget is that of all of them together.
            processes_per_test: usize = 1,
            /// The result of a test that failed over memory. Text it owns
            /// comes from the allocator, like `deserialize`'s.
            memoryFailureResult: *const fn (Allocator, MemoryFailure) Result,
        } = null,
        /// Called from the parent thread right before launching each test.
        /// Use for "RUN <name>" logging—keeps it coherent across N workers.
        onTestStarted: ?*const fn (Spec) void = null,
        /// Restrict a spec to one named backend when the parent passes
        /// `--worker-backend <name>` alongside `--worker <idx>` (Phase-2
        /// crash attribution). The runner interprets the name.
        applyWorkerBackend: ?*const fn (*Spec, []const u8) void = null,
    };
}

/// Comptime-generic fork-based process pool.
pub fn ProcessPool(comptime Spec: type, comptime Result: type, comptime cfg: PoolConfig(Spec, Result)) type {
    return struct {
        const ChildSlot = struct {
            pid: posix.pid_t,
            pipe_fd: posix.fd_t,
            test_index: usize,
            worker_index: usize,
            start_ns: u64,
            start_time_ms: i64,
            timeout_ms: u64,
            buf: std.ArrayListUnmanaged(u8),
            timed_out: bool,
            /// The largest resident size read while the test ran.
            seen_rss_bytes: u64,
            /// The most any one process of the test may hold resident.
            budget_bytes: u64,
            /// Whether the pool killed the test for going over its budget.
            over_budget: bool,
        };

        var global_slots: ?[]?ChildSlot = null;

        fn timeoutForSpec(spec: Spec, default_timeout_ms: u64) u64 {
            return if (cfg.getTimeoutMs) |getTimeoutMs|
                getTimeoutMs(spec, default_timeout_ms)
            else
                default_timeout_ms;
        }

        /// The most any one process of `spec` may hold resident on this host.
        pub fn budgetBytes(spec: Spec) u64 {
            const budget = cfg.memory_budget orelse return std.math.maxInt(u64);
            const process_bytes = budget.processBytes(spec);
            return if (comptime has_fork) process_bytes else process_bytes * budget.processes_per_test;
        }

        /// How many of `specs` to run at once: `requested` when the command
        /// line names a number, otherwise one per CPU, or fewer when that many
        /// tests at the largest of their memory budgets would not fit in the
        /// host's memory.
        pub fn workerCount(requested: ?usize, specs: []const Spec) usize {
            if (requested) |count| return @max(1, count);
            const cpu_count = std.Thread.getCpuCount() catch 1;
            const by_cpu = @max(1, @min(cpu_count, specs.len));
            const budget = cfg.memory_budget orelse return by_cpu;
            const memory = host_memory.host() orelse return by_cpu;
            var process_bytes: u64 = 1;
            for (specs) |spec| process_bytes = @max(process_bytes, budget.processBytes(spec));
            const test_bytes = process_bytes * budget.processes_per_test;
            const count = host_memory.workersThatFit(memory.available_bytes, host_memory_reserve, test_bytes, by_cpu);
            if (count < by_cpu) {
                std.debug.print("{d} MiB of RAM available: running {d} tests at once instead of {d}, at up to {d} MiB each\n", .{
                    memory.available_bytes / host_memory.mib,
                    count,
                    by_cpu,
                    test_bytes / host_memory.mib,
                });
            }
            return count;
        }

        fn recordPeak(spans: ?[]?PoolSpan, test_index: usize, peak_rss_bytes: ?u64) void {
            const target_spans = spans orelse return;
            if (target_spans[test_index]) |*span| span.peak_rss_bytes = peak_rss_bytes;
        }

        fn recordSpan(
            spans: ?[]?PoolSpan,
            test_index: usize,
            worker_index: usize,
            start_ns: u64,
            end_ns: u64,
        ) void {
            const target_spans = spans orelse return;
            if (test_index >= target_spans.len) return;
            target_spans[test_index] = .{
                .test_index = test_index,
                .worker_index = worker_index,
                .start_ns = start_ns,
                .end_ns = @max(start_ns, end_ns),
            };
        }

        fn sigintHandler(_: posix.SIG) callconv(.c) void {
            const slots = global_slots orelse return;
            for (slots) |slot_opt| {
                if (slot_opt) |slot| killTest(&slot);
            }
            const default_action = posix.Sigaction{
                .handler = .{ .handler = posix.SIG.DFL },
                .mask = posix.sigemptyset(),
                .flags = 0,
            };
            posix.sigaction(posix.SIG.INT, &default_action, null);
            _ = std.c.raise(posix.SIG.INT);
        }

        fn launchChild(
            io: std.Io,
            slot: *?ChildSlot,
            specs: []const Spec,
            test_idx: usize,
            worker_index: usize,
            timeout_ms: u64,
            pool_start_ns: u64,
            spans: ?[]?PoolSpan,
            child_debug: ChildDebugOptions,
        ) bool {
            if (comptime !has_fork) return false;

            const start_ns = monotonicNs() -| pool_start_ns;
            if (cfg.onTestStarted) |cb| cb(specs[test_idx]);
            const test_timeout_ms = timeoutForSpec(specs[test_idx], timeout_ms);

            const pipe_fds = pipe() catch {
                recordSpan(spans, test_idx, worker_index, start_ns, monotonicNs() -| pool_start_ns);
                return false;
            };

            const pid = fork() catch {
                closeFd(pipe_fds[0]);
                closeFd(pipe_fds[1]);
                recordSpan(spans, test_idx, worker_index, start_ns, monotonicNs() -| pool_start_ns);
                return false;
            };

            if (pid == 0) {
                // === Child process ===
                closeFd(pipe_fds[0]);
                setCloseOnExec(pipe_fds[1]);

                if (cfg.use_process_groups) {
                    _ = std.c.setsid();
                }
                host_memory.volunteerForOomKill();

                if (child_debug.child_log_dir) |dir| redirectChildStderr(dir, test_idx);
                if (child_debug.freeze_on_crash) installFreezeOnCrash();
                if (child_debug.child_log_dir != null and @hasField(Spec, "name")) {
                    std.debug.print("[child] test={d} name={s}\n", .{ test_idx, specs[test_idx].name });
                }

                // The child frees as it goes, so memory a test releases (ARC
                // churn in deep programs especially) is reusable within the
                // test; whatever it never frees is reclaimed by `_exit`.
                var debug_allocator: std.heap.DebugAllocator(.{
                    .stack_trace_frames = build_options.debug_gpa_stack_trace_frames,
                }) = .init;
                const base_allocator = if (child_debug.debug_allocator) base: {
                    collections.SingleThreadArena.pass_through = true;
                    break :base debug_allocator.allocator();
                } else std.heap.smp_allocator;
                var injector: AllocationFailureInjector = undefined;
                const allocator = if (child_debug.fail_alloc) |fail_alloc| injected: {
                    injector = AllocationFailureInjector.init(base_allocator, fail_alloc, test_idx);
                    break :injected injector.allocator();
                } else base_allocator;

                const result = cfg.runTest(io, allocator, specs[test_idx], test_timeout_ms);
                cfg.serialize(pipe_fds[1], result);
                closeFd(pipe_fds[1]);
                std.c._exit(0);
            }

            // === Parent ===
            closeFd(pipe_fds[1]);
            slot.* = .{
                .pid = pid,
                .pipe_fd = pipe_fds[0],
                .test_index = test_idx,
                .worker_index = worker_index,
                .start_ns = start_ns,
                .start_time_ms = milliTimestamp(),
                .timeout_ms = test_timeout_ms,
                .buf = .empty,
                .timed_out = false,
                .seen_rss_bytes = 0,
                .budget_bytes = budgetBytes(specs[test_idx]),
                .over_budget = false,
            };
            return true;
        }

        fn reapChild(slot: *?ChildSlot, results: []Result, gpa: Allocator, pool_start_ns: u64, spans: ?[]?PoolSpan) void {
            var s = slot.* orelse return;
            slot.* = null;

            drainPipe(s.pipe_fd, &s.buf);
            closeFd(s.pipe_fd);

            const reaped = reap(s.pid);
            const term_signal: u8 = @truncate(reaped.status & 0x7f);
            const peak_rss_bytes = @max(reaped.peak_rss_bytes, s.seen_rss_bytes);

            if (s.timed_out) {
                results[s.test_index] = cfg.timeout_result;
            } else if (memoryFailureResult(gpa, &s, term_signal, peak_rss_bytes)) |result| {
                results[s.test_index] = result;
            } else if (term_signal != 0) {
                results[s.test_index] = cfg.default_result;
            } else {
                results[s.test_index] = cfg.deserialize(s.buf.items, gpa) orelse
                    cfg.default_result;
            }

            recordSpan(spans, s.test_index, s.worker_index, s.start_ns, monotonicNs() -| pool_start_ns);
            recordPeak(spans, s.test_index, peak_rss_bytes);
            s.buf.deinit(std.heap.smp_allocator);
        }

        /// The result of a finished test that failed over memory, or null when
        /// its memory use was within the pool's budget. The kernel states every process's
        /// peak when it exits, so a test that goes over the budget fails
        /// whether or not `killOverBudget` read it at its peak.
        fn memoryFailureResult(gpa: Allocator, slot: *const ChildSlot, term_signal: u8, peak_rss_bytes: u64) ?Result {
            const budget = cfg.memory_budget orelse return null;
            const over_budget = slot.over_budget or peak_rss_bytes > slot.budget_bytes;
            if (!over_budget and term_signal != @backingInt(posix.SIG.KILL)) return null;
            return budget.memoryFailureResult(gpa, .{
                .reason = if (over_budget) .over_budget else .killed_by_host,
                .peak_rss_bytes = peak_rss_bytes,
                .budget_bytes = slot.budget_bytes,
            });
        }

        fn killTest(slot: *const ChildSlot) void {
            posixKill(if (cfg.use_process_groups) -slot.pid else slot.pid, posix.SIG.KILL) catch {};
        }

        /// Kills a test with a process over the pool's budget now, before its
        /// growth can exhaust the host's memory.
        fn killOverBudget(slot: *ChildSlot) void {
            if (cfg.memory_budget == null) return;
            if (slot.over_budget or slot.timed_out) return;
            const largest = host_memory.largestInTree(slot.pid) orelse return;
            slot.seen_rss_bytes = @max(slot.seen_rss_bytes, largest.resident_bytes);
            if (largest.resident_bytes <= slot.budget_bytes) return;
            slot.over_budget = true;
            // The process that grew may be a descendant in a session of its
            // own, which killing the test's process does not reach.
            posixKill(largest.pid, posix.SIG.KILL) catch {};
            killTest(slot);
        }

        fn drainPipe(fd: posix.fd_t, buf: *std.ArrayListUnmanaged(u8)) void {
            var read_buf: [4096]u8 = undefined;
            while (true) {
                const n = posixRead(fd, &read_buf) catch break;
                if (n == 0) break;
                buf.appendSlice(std.heap.smp_allocator, read_buf[0..n]) catch break;
            }
        }

        /// Run tests using a fork-based process pool.
        /// On Windows, dispatches to a `std.process.Child`-based pool when
        /// `worker_argv_template` is provided (the runner knows how to re-invoke
        /// itself as a single-test worker); otherwise falls back to sequential
        /// in-process execution.
        pub fn run(
            io: std.Io,
            specs: []const Spec,
            results: []Result,
            max_children: usize,
            timeout_ms: u64,
            gpa: Allocator,
            worker_argv_template: ?[]const []const u8,
        ) void {
            runWithSpans(io, specs, results, null, max_children, timeout_ms, gpa, worker_argv_template, .{});
        }

        pub fn runWithSpans(
            io: std.Io,
            specs: []const Spec,
            results: []Result,
            spans: ?[]?PoolSpan,
            max_children: usize,
            timeout_ms: u64,
            gpa: Allocator,
            worker_argv_template: ?[]const []const u8,
            child_debug: ChildDebugOptions,
        ) void {
            const pool_start_ns = monotonicNs();
            if (comptime !has_fork) {
                if (worker_argv_template) |tmpl| {
                    runChildPool(io, specs, results, spans, max_children, timeout_ms, gpa, tmpl, pool_start_ns);
                } else {
                    runSequential(io, specs, results, spans, gpa, timeout_ms, pool_start_ns);
                }
                return;
            }
            // On POSIX, children are forked in-place; the runtime template is
            // unused. It remains in the signature for a uniform API.
            _ = &worker_argv_template;

            const slots = gpa.alloc(?ChildSlot, max_children) catch {
                std.debug.print("fatal: failed to allocate process pool slots\n", .{});
                return;
            };
            defer gpa.free(slots);
            @memset(slots, null);

            // Install SIGINT handler
            global_slots = slots;
            defer global_slots = null;
            const sa = posix.Sigaction{
                .handler = .{ .handler = &sigintHandler },
                .mask = posix.sigemptyset(),
                .flags = 0,
            };
            posix.sigaction(posix.SIG.INT, &sa, null);

            const poll_fds = gpa.alloc(posix.pollfd, max_children) catch return;
            defer gpa.free(poll_fds);
            const poll_map = gpa.alloc(usize, max_children) catch return;
            defer gpa.free(poll_map);

            const is_tty = std.Io.File.stderr().isTty(io) catch false;
            const progress_interval_ns = testProgressIntervalNs(is_tty);

            var next_test: usize = 0;
            var completed: usize = 0;
            var progress_timer = Timer.start() catch unreachable; // Timer.start always succeeds; monotonicNs rejects unsupported clocks at compile time
            var last_progress_ns: u64 = 0;
            const poll_timeout_ms: c_int = if (cfg.memory_budget != null) memory_check_interval_ms else 500;
            var last_memory_check_ms = milliTimestamp();

            // Fill initial slots
            for (slots, 0..) |*slot, worker_index| {
                if (next_test >= specs.len) break;
                if (!launchChild(io, slot, specs, next_test, worker_index, timeout_ms, pool_start_ns, spans, child_debug)) {
                    results[next_test] = cfg.default_result;
                    completed += 1;
                }
                next_test += 1;
            }

            // Main event loop
            while (completed < specs.len) {
                var n_poll: usize = 0;
                for (slots, 0..) |slot, i| {
                    if (slot != null) {
                        poll_fds[n_poll] = .{
                            .fd = slot.?.pipe_fd,
                            .events = posix.POLL.IN | posix.POLL.HUP,
                            .revents = 0,
                        };
                        poll_map[n_poll] = i;
                        n_poll += 1;
                    }
                }
                if (n_poll == 0) break;

                _ = posixPoll(poll_fds[0..n_poll], poll_timeout_ms) catch 0;

                for (poll_fds[0..n_poll], 0..) |pfd, pi| {
                    const slot_idx = poll_map[pi];
                    if (pfd.revents & posix.POLL.IN != 0) {
                        var read_buf: [4096]u8 = undefined;
                        const n = posixRead(pfd.fd, &read_buf) catch 0;
                        if (n > 0) {
                            if (slots[slot_idx]) |*s| {
                                s.buf.appendSlice(std.heap.smp_allocator, read_buf[0..n]) catch {};
                            }
                        }
                    }
                    if (pfd.revents & (posix.POLL.HUP | posix.POLL.ERR | posix.POLL.NVAL) != 0) {
                        reapChild(&slots[slot_idx], results, gpa, pool_start_ns, spans);
                        completed += 1;

                        if (next_test < specs.len) {
                            if (!launchChild(io, &slots[slot_idx], specs, next_test, slot_idx, timeout_ms, pool_start_ns, spans, child_debug)) {
                                results[next_test] = cfg.default_result;
                                completed += 1;
                            }
                            next_test += 1;
                        }
                    }
                }

                const now = milliTimestamp();
                if (cfg.memory_budget != null and now - last_memory_check_ms >= memory_check_interval_ms) {
                    last_memory_check_ms = now;
                    for (slots) |*slot_opt| {
                        if (slot_opt.*) |*slot| killOverBudget(slot);
                    }
                }

                // Check timeouts
                for (slots) |*slot_opt| {
                    if (slot_opt.*) |*slot| {
                        if (slot.timeout_ms == 0) continue;
                        const elapsed: u64 = @intCast(@max(0, now - slot.start_time_ms));
                        const kill_after_ms = slot.timeout_ms +| cfg.timeout_report_grace_ms;
                        if (elapsed > kill_after_ms and !slot.timed_out) {
                            slot.timed_out = true;
                            const test_name = cfg.getName(specs[slot.test_index]);
                            std.debug.print("\n  HANG  {s}  ({d}ms)—killing\n", .{ test_name, elapsed });
                            killTest(slot);
                        }
                    }
                }

                // TTY progress updates in-place. Non-TTY progress is opt-in via
                // -Dtest-progress-interval-ms and prints one factual line per interval.
                const progress_elapsed = progress_timer.read();
                if (progress_interval_ns != 0 and progress_elapsed - last_progress_ns >= progress_interval_ns) {
                    last_progress_ns = progress_elapsed;
                    printPoolProgress(is_tty, completed, specs.len, progress_elapsed);
                }
            }

            if (is_tty) {
                std.debug.print("\r{s}\r", .{@as([72]u8, @splat(' '))});
            }
        }

        /// Run this process as one pool worker when the parent spawned it
        /// with `--worker <idx>` (single-shot: run that spec, serialize the
        /// result to stdout, exit) or `--worker-stream` (persistent: read
        /// decimal spec indices from stdin one per line, write a
        /// u32-length-prefixed result frame per index, loop until stdin
        /// EOFs). Returns true when the process served as a worker and the
        /// caller must return without starting its own pool—a worker that
        /// fell through would recursively spawn workers. The caller must pass
        /// the same specs, in the same order, that the parent pool sees:
        /// `buildWorkerArgvTemplate` preserves every selection flag so both
        /// sides derive identical spec lists, keeping protocol indices
        /// aligned.
        pub fn runWorkerMode(io: std.Io, cli: StandardArgs, specs: []const Spec, timeout_ms: u64) bool {
            if (cli.worker_index) |idx| {
                if (idx >= specs.len) std.process.exit(2);
                var spec = specs[idx];
                if (cli.worker_backend) |backend| {
                    if (cfg.applyWorkerBackend) |apply| apply(&spec, backend);
                }
                // Process exit reclaims whatever the test leaves unfreed.
                const result = cfg.runTest(io, std.heap.smp_allocator, spec, timeoutForSpec(spec, timeout_ms));
                cfg.serialize(stdoutFd(), result);
                return true;
            }
            if (!cli.worker_stream) return false;

            var test_memory: ReclaimingAllocator = .{ .child_allocator = std.heap.smp_allocator };
            defer test_memory.reclaim();
            const stdout_handle = stdoutFd();
            const stdin_handle = stdinFd();

            var line_buf: [32]u8 = undefined;
            while (true) {
                var line_len: usize = 0;
                const line = while (true) {
                    if (line_len >= line_buf.len) return true; // malformed index line
                    const n = posixRead(stdin_handle, line_buf[line_len .. line_len + 1]) catch return true;
                    if (n == 0) return true; // EOF—parent is done
                    if (line_buf[line_len] == '\n') break line_buf[0..line_len];
                    line_len += 1;
                };
                const idx = std.fmt.parseInt(usize, line, 10) catch continue;
                if (idx >= specs.len) continue;

                const result = cfg.runTest(io, test_memory.allocator(), specs[idx], timeoutForSpec(specs[idx], timeout_ms));
                cfg.serializeStreamed(stdout_handle, result);
                // The result bytes have reached the parent, so nothing the
                // test left unfreed is needed.
                test_memory.reclaim();
            }
        }

        /// Sequential fallback for platforms without fork (Windows).
        /// Effectively unused under the Child-based path; kept as defense in
        /// depth for callers that don't build a `worker_argv_template`.
        fn runSequential(
            io: std.Io,
            specs: []const Spec,
            results: []Result,
            spans: ?[]?PoolSpan,
            gpa: Allocator,
            timeout_ms: u64,
            pool_start_ns: u64,
        ) void {
            var test_memory: ReclaimingAllocator = .{ .child_allocator = std.heap.smp_allocator };
            for (specs, 0..) |spec, i| {
                defer test_memory.reclaim();
                const start_ns = monotonicNs() -| pool_start_ns;
                if (cfg.onTestStarted) |cb| cb(spec);
                const test_timeout_ms = timeoutForSpec(spec, timeout_ms);
                const unstable_result = cfg.runTest(io, test_memory.allocator(), spec, test_timeout_ms);
                results[i] = cfg.stabilizeResult(gpa, unstable_result);
                recordSpan(spans, i, 0, start_ns, monotonicNs() -| pool_start_ns);
            }
        }

        // Windows-only Child-based parallel executor. See test_harness.zig
        // module doc and `Pool.run` for the dispatch logic.

        /// Outcome of `spawnSingleWorker`. Callers distinguish ok/crash/timeout
        /// so they can synthesize placeholder results instead of reading
        /// undefined memory from a `default_result`.
        pub const SingleWorkerOutcome = union(enum) {
            ok: Result,
            crashed: void,
            timed_out: void,
            over_budget: MemoryFailure,
        };

        /// How a single worker ended, and the most memory it held resident
        /// where the host states it.
        pub const SingleWorkerRun = struct {
            outcome: SingleWorkerOutcome,
            peak_rss_bytes: ?u64 = null,
        };

        const ActiveChild = struct {
            job: windows_job.Handle,
            process: std.process.Child.Id,
            /// The worker's peak resident size before this test.
            peak_before_bytes: u64,
            budget_bytes: u64,
            over_budget: bool,
            test_index: usize,
            worker_index: usize,
            start_ns: u64,
            start_ms: i64,
            timeout_ms: u64,
            timed_out: bool,
        };

        const ChildPoolState = struct {
            io: std.Io,
            next_test: std.atomic.Value(usize),
            slots: []?ActiveChild,
            slots_mutex: std.Io.Mutex,
            watchdog_done: std.atomic.Value(bool),
            template: []const []const u8,
            timeout_ms: u64,
            gpa: Allocator,
            specs: []const Spec,
            results: []Result,
            spans: ?[]?PoolSpan,
            pool_start_ns: u64,
        };

        fn runChildPool(
            io: std.Io,
            specs: []const Spec,
            results: []Result,
            spans: ?[]?PoolSpan,
            max_children: usize,
            timeout_ms: u64,
            gpa: Allocator,
            template: []const []const u8,
            pool_start_ns: u64,
        ) void {
            if (comptime builtin.os.tag != .windows) {
                runSequential(io, specs, results, spans, gpa, timeout_ms, pool_start_ns);
                return;
            }
            if (!cfg.windows_persistent_workers) {
                runChildPoolSingleShot(io, specs, results, spans, max_children, timeout_ms, gpa, template, pool_start_ns);
                return;
            }

            const slots = gpa.alloc(?ActiveChild, max_children) catch {
                std.debug.print("fatal: failed to allocate child-pool slots\n", .{});
                return;
            };
            defer gpa.free(slots);
            @memset(slots, null);

            var state = ChildPoolState{
                .io = io,
                .next_test = std.atomic.Value(usize).init(0),
                .slots = slots,
                .slots_mutex = .init,
                .watchdog_done = std.atomic.Value(bool).init(false),
                .template = template,
                .timeout_ms = timeout_ms,
                .gpa = gpa,
                .specs = specs,
                .results = results,
                .spans = spans,
                .pool_start_ns = pool_start_ns,
            };

            const threads = gpa.alloc(std.Thread, max_children) catch return;
            defer gpa.free(threads);

            var spawned: usize = 0;
            for (threads, 0..) |*t, i| {
                t.* = std.Thread.spawn(.{}, workerThread, .{ &state, i }) catch break;
                spawned += 1;
            }

            const watchdog = std.Thread.spawn(.{}, watchdogThread, .{&state}) catch null;

            for (threads[0..spawned]) |t| t.join();

            state.watchdog_done.store(true, .release);
            if (watchdog) |wd| wd.join();
        }

        const SingleShotChildPoolState = struct {
            io: std.Io,
            next_test: std.atomic.Value(usize),
            template: []const []const u8,
            timeout_ms: u64,
            gpa: Allocator,
            specs: []const Spec,
            results: []Result,
            spans: ?[]?PoolSpan,
            pool_start_ns: u64,
        };

        fn runChildPoolSingleShot(
            io: std.Io,
            specs: []const Spec,
            results: []Result,
            spans: ?[]?PoolSpan,
            max_children: usize,
            timeout_ms: u64,
            gpa: Allocator,
            template: []const []const u8,
            pool_start_ns: u64,
        ) void {
            var state = SingleShotChildPoolState{
                .io = io,
                .next_test = std.atomic.Value(usize).init(0),
                .template = template,
                .timeout_ms = timeout_ms,
                .gpa = gpa,
                .specs = specs,
                .results = results,
                .spans = spans,
                .pool_start_ns = pool_start_ns,
            };

            const threads = gpa.alloc(std.Thread, max_children) catch return;
            defer gpa.free(threads);

            var spawned: usize = 0;
            for (threads, 0..) |*t, worker_index| {
                t.* = std.Thread.spawn(.{}, singleShotWorkerThread, .{ &state, worker_index }) catch break;
                spawned += 1;
            }

            for (threads[0..spawned]) |t| t.join();
        }

        fn overBudgetResult(gpa: Allocator, failure: MemoryFailure) Result {
            const budget = cfg.memory_budget orelse return cfg.default_result;
            return budget.memoryFailureResult(gpa, failure);
        }

        fn singleShotWorkerThread(state: *SingleShotChildPoolState, worker_index: usize) void {
            while (true) {
                const idx = state.next_test.fetchAdd(1, .monotonic);
                if (idx >= state.specs.len) return;

                const start_ns = monotonicNs() -| state.pool_start_ns;
                if (cfg.onTestStarted) |cb| cb(state.specs[idx]);
                const test_timeout_ms = timeoutForSpec(state.specs[idx], state.timeout_ms);

                const runner_index = if (cfg.getWorkerIndex) |getIndex| getIndex(state.specs[idx]) else idx;
                const worker_run = spawnSingleWorker(state.io, state.gpa, state.template, runner_index, &.{}, test_timeout_ms, budgetBytes(state.specs[idx]));
                state.results[idx] = switch (worker_run.outcome) {
                    .ok => |result| result,
                    .timed_out => cfg.timeout_result,
                    .crashed => cfg.default_result,
                    .over_budget => |failure| overBudgetResult(state.gpa, failure),
                };
                recordSpan(state.spans, idx, worker_index, start_ns, monotonicNs() -| state.pool_start_ns);
                recordPeak(state.spans, idx, worker_run.peak_rss_bytes);
            }
        }

        /// One persistent Child per worker thread. Spawns once in
        /// `--worker-stream` mode, then loops: pull next test index from the
        /// shared atomic counter, write `"<idx>\n"` to stdin, read a `u32`
        /// length + that many bytes from stdout, pass to `cfg.deserialize`.
        /// Closes stdin when the counter is exhausted; the worker reads EOF
        /// and exits cleanly. Amortizes Child-spawn + main-bootstrap +
        /// builtin-load cost across many tests on the same worker.
        ///
        /// A process's peak resident size never falls, so a test that goes over
        /// its memory budget ends its Child, and the thread spawns another.
        ///
        /// Crash recovery is intentionally minimal: any I/O error mid-stream
        /// marks the in-flight test as crashed and exits the thread. Other
        /// workers continue; the runner's Phase-2 retry pass handles
        /// per-backend attribution for any test that lost its details.
        fn workerThread(state: *ChildPoolState, slot_idx: usize) void {
            while (runPersistentChild(state, slot_idx) == .replace_child) {}
        }

        const ChildEnd = enum { done, replace_child };

        fn runPersistentChild(state: *ChildPoolState, slot_idx: usize) ChildEnd {
            const gpa = state.gpa;
            const io = state.io;

            const job = windows_job.create() catch return .done;
            defer windows_job.close(job);

            var argv: std.ArrayListUnmanaged([]const u8) = .empty;
            defer argv.deinit(gpa);
            argv.appendSlice(gpa, state.template) catch return .done;
            argv.append(gpa, "--worker-stream") catch return .done;

            var child = std.process.spawn(io, .{
                .argv = argv.items,
                .stdin = .pipe,
                .stdout = .pipe,
                .stderr = .inherit,
                .start_suspended = true,
            }) catch return .done;

            windows_job.assign(job, child.id.?) catch {
                child.kill(io);
                return .done;
            };
            windows_job.resumeChild(&child) catch {
                child.kill(io);
                return .done;
            };

            defer {
                if (child.stdin) |stdin| stdin.close(io);
                child.stdin = null;
                if (child.id != null) _ = child.wait(io) catch {};
            }

            while (true) {
                const idx = state.next_test.fetchAdd(1, .monotonic);
                if (idx >= state.specs.len) return .done;

                const start_ns = monotonicNs() -| state.pool_start_ns;
                if (cfg.onTestStarted) |cb| cb(state.specs[idx]);
                const test_timeout_ms = timeoutForSpec(state.specs[idx], state.timeout_ms);

                state.slots_mutex.lockUncancelable(io);
                state.slots[slot_idx] = ActiveChild{
                    .job = job,
                    .process = child.id.?,
                    .peak_before_bytes = host_memory.windowsPeakResidentBytes(child.id.?) orelse 0,
                    .budget_bytes = budgetBytes(state.specs[idx]),
                    .over_budget = false,
                    .test_index = idx,
                    .worker_index = slot_idx,
                    .start_ns = start_ns,
                    .start_ms = milliTimestamp(),
                    .timeout_ms = test_timeout_ms,
                    .timed_out = false,
                };
                state.slots_mutex.unlock(io);

                const runner_index = if (cfg.getWorkerIndex) |getIndex| getIndex(state.specs[idx]) else idx;
                const cmd = std.fmt.allocPrint(gpa, "{d}\n", .{runner_index}) catch {
                    return failTest(state, slot_idx);
                };
                defer gpa.free(cmd);

                const child_stdin = child.stdin orelse {
                    return failTest(state, slot_idx);
                };
                if (fileWriteAll(io, child_stdin, cmd)) |_| {} else |_| {
                    return failTest(state, slot_idx);
                }

                var length_bytes: [4]u8 = undefined;
                const child_stdout = child.stdout orelse {
                    return failTest(state, slot_idx);
                };
                if (fileReadExactly(io, child_stdout, &length_bytes)) |_| {} else |_| {
                    return failTest(state, slot_idx);
                }
                const length = std.mem.readInt(u32, &length_bytes, .little);

                const payload = gpa.alloc(u8, length) catch {
                    return failTest(state, slot_idx);
                };
                defer gpa.free(payload);
                if (fileReadExactly(io, child_stdout, payload)) |_| {} else |_| {
                    return failTest(state, slot_idx);
                }

                const slot = takeSlot(state, slot_idx);
                const memory = finishedTestMemory(&slot);
                state.results[idx] = if (slot.timed_out)
                    cfg.timeout_result
                else if (memory.failure) |failure|
                    overBudgetResult(gpa, failure)
                else
                    cfg.deserialize(payload, gpa) orelse cfg.default_result;
                recordSpan(state.spans, idx, slot_idx, start_ns, monotonicNs() -| state.pool_start_ns);
                recordPeak(state.spans, idx, memory.peak_rss_bytes);
                if (memory.failure != null) return .replace_child;
            }
        }

        /// Ends the watchdog's hold on the slot's test.
        fn takeSlot(state: *ChildPoolState, slot_idx: usize) ActiveChild {
            state.slots_mutex.lockUncancelable(state.io);
            defer state.slots_mutex.unlock(state.io);
            const slot = state.slots[slot_idx].?;
            state.slots[slot_idx] = null;
            return slot;
        }

        const TestMemory = struct {
            /// Null when the test did not raise its worker's peak.
            peak_rss_bytes: ?u64,
            failure: ?MemoryFailure,
        };

        fn finishedTestMemory(slot: *const ActiveChild) TestMemory {
            const peak = host_memory.windowsPeakResidentBytes(slot.process) orelse return .{ .peak_rss_bytes = null, .failure = null };
            return .{
                .peak_rss_bytes = if (peak > slot.peak_before_bytes) peak else null,
                .failure = if (peak > slot.budget_bytes) .{
                    .reason = .over_budget,
                    .peak_rss_bytes = peak,
                    .budget_bytes = slot.budget_bytes,
                } else null,
            };
        }

        /// Records the slot's test as failed because its Child stopped
        /// answering.
        fn failTest(state: *ChildPoolState, slot_idx: usize) ChildEnd {
            const slot = takeSlot(state, slot_idx);
            const memory = finishedTestMemory(&slot);
            state.results[slot.test_index] = if (slot.timed_out)
                cfg.timeout_result
            else if (memory.failure) |failure|
                overBudgetResult(state.gpa, failure)
            else
                cfg.default_result;
            recordSpan(state.spans, slot.test_index, slot.worker_index, slot.start_ns, monotonicNs() -| state.pool_start_ns);
            recordPeak(state.spans, slot.test_index, memory.peak_rss_bytes);
            return if (memory.failure != null) .replace_child else .done;
        }

        fn fileWriteAll(io: std.Io, file: std.Io.File, bytes: []const u8) !void {
            try file.writeStreamingAll(io, bytes);
        }

        fn fileReadExactly(io: std.Io, file: std.Io.File, out: []u8) !void {
            var off: usize = 0;
            while (off < out.len) {
                const n = file.readStreaming(io, &.{out[off..]}) catch |err| switch (err) {
                    error.EndOfStream => return error.UnexpectedEof,
                    else => return err,
                };
                if (n == 0) return error.UnexpectedEof;
                off += n;
            }
        }

        fn watchdogThread(state: *ChildPoolState) void {
            const io = state.io;
            while (!state.watchdog_done.load(.acquire)) {
                // Swallow cancel: watchdog cleanup happens on the next tick.
                std.Io.sleep(io, std.Io.Duration.fromMilliseconds(100), .awake) catch {};

                const now = milliTimestamp();
                state.slots_mutex.lockUncancelable(io);
                defer state.slots_mutex.unlock(io);
                for (state.slots) |*slot_opt| {
                    if (slot_opt.*) |*slot| {
                        if (!slot.over_budget and (host_memory.windowsPeakResidentBytes(slot.process) orelse 0) > slot.budget_bytes) {
                            slot.over_budget = true;
                            windows_job.terminate(slot.job, 1);
                        }
                        if (slot.timeout_ms == 0) continue;
                        const elapsed: u64 = @intCast(@max(0, now - slot.start_ms));
                        const kill_after_ms = slot.timeout_ms +| cfg.timeout_report_grace_ms;
                        if (elapsed > kill_after_ms and !slot.timed_out and !slot.over_budget) {
                            slot.timed_out = true;
                            windows_job.terminate(slot.job, 1);
                        }
                    }
                }
            }
        }

        /// Spawn one Child worker for a specific test index, with optional
        /// extra args (e.g. `--worker-backend dev`), and return its outcome.
        /// Used by runner Phase-2 retry: re-run a failing test once per
        /// backend to attribute the crash. A worker that holds more than
        /// `budget_bytes` resident is killed.
        pub fn spawnSingleWorker(
            io: std.Io,
            gpa: Allocator,
            template: []const []const u8,
            test_index: usize,
            extra_args: []const []const u8,
            timeout_ms: u64,
            budget_bytes: u64,
        ) SingleWorkerRun {
            if (comptime builtin.os.tag != .windows) {
                return .{ .outcome = .crashed }; // Not supported off-Windows (POSIX uses fork path).
            }

            const idx_str = std.fmt.allocPrint(gpa, "{d}", .{test_index}) catch return .{ .outcome = .crashed };
            defer gpa.free(idx_str);

            var argv: std.ArrayListUnmanaged([]const u8) = .empty;
            defer argv.deinit(gpa);
            argv.appendSlice(gpa, template) catch return .{ .outcome = .crashed };
            argv.append(gpa, "--worker") catch return .{ .outcome = .crashed };
            argv.append(gpa, idx_str) catch return .{ .outcome = .crashed };
            argv.appendSlice(gpa, extra_args) catch return .{ .outcome = .crashed };

            const job = windows_job.create() catch return .{ .outcome = .crashed };
            defer windows_job.close(job);

            var child = std.process.spawn(io, .{
                .argv = argv.items,
                .stdout = .pipe,
                .stderr = .inherit,
                .start_suspended = true,
            }) catch return .{ .outcome = .crashed };

            windows_job.assign(job, child.id.?) catch {
                child.kill(io);
                return .{ .outcome = .crashed };
            };
            windows_job.resumeChild(&child) catch {
                child.kill(io);
                return .{ .outcome = .crashed };
            };

            // Foreground watchdog: a thread that kills the worker's complete
            // Job Object tree if it goes over its time or memory budget. Pairs
            // with the synchronous read-then-wait below.
            const Watch = struct {
                io: std.Io,
                job: windows_job.Handle,
                /// Null once the worker is waited on, which closes the handle.
                process: ?std.process.Child.Id,
                process_mutex: std.Io.Mutex,
                budget_bytes: u64,
                /// Null when the worker has no time budget.
                deadline_ms: ?i64,
                timed_out: std.atomic.Value(bool),
                done: std.atomic.Value(bool),

                fn readPeak(self: *@This()) ?u64 {
                    self.process_mutex.lockUncancelable(self.io);
                    defer self.process_mutex.unlock(self.io);
                    return host_memory.windowsPeakResidentBytes(self.process orelse return null);
                }

                fn forgetProcess(self: *@This()) void {
                    self.process_mutex.lockUncancelable(self.io);
                    defer self.process_mutex.unlock(self.io);
                    self.process = null;
                }

                fn run(self: *@This()) void {
                    while (!self.done.load(.acquire)) {
                        // Swallow cancel: outer loop re-checks `done` and the deadline.
                        std.Io.sleep(self.io, std.Io.Duration.fromMilliseconds(100), .awake) catch {};
                        if (self.done.load(.acquire)) return;
                        if ((self.readPeak() orelse 0) > self.budget_bytes) {
                            windows_job.terminate(self.job, 1);
                            return;
                        }
                        const deadline_ms = self.deadline_ms orelse continue;
                        if (milliTimestamp() >= deadline_ms) {
                            self.timed_out.store(true, .release);
                            windows_job.terminate(self.job, 1);
                            return;
                        }
                    }
                }
            };

            const kill_after_ms = timeout_ms +| cfg.timeout_report_grace_ms;
            var watch = Watch{
                .io = io,
                .job = job,
                .process = child.id.?,
                .process_mutex = .init,
                .budget_bytes = budget_bytes,
                .deadline_ms = if (timeout_ms > 0) milliTimestamp() + @as(i64, @intCast(kill_after_ms)) else null,
                .timed_out = std.atomic.Value(bool).init(false),
                .done = std.atomic.Value(bool).init(false),
            };
            const watch_thread = if (timeout_ms > 0 or cfg.memory_budget != null)
                std.Thread.spawn(.{}, Watch.run, .{&watch}) catch null
            else
                null;

            var buf: std.ArrayListUnmanaged(u8) = .empty;
            defer buf.deinit(gpa);
            var read_buf: [4096]u8 = undefined;
            while (true) {
                const n = child.stdout.?.readStreaming(io, &.{&read_buf}) catch break;
                if (n == 0) break;
                buf.appendSlice(gpa, read_buf[0..n]) catch break;
            }

            // The worker has closed its output, so its peak is final.
            const peak_rss_bytes = watch.readPeak();
            watch.forgetProcess();
            const term = if (child.id != null)
                child.wait(io) catch std.process.Child.Term{ .unknown = 0 }
            else
                std.process.Child.Term{ .unknown = 0 };

            watch.done.store(true, .release);
            if (watch_thread) |t| t.join();

            if (watch.timed_out.load(.acquire)) return .{ .outcome = .timed_out, .peak_rss_bytes = peak_rss_bytes };
            if (peak_rss_bytes) |peak| {
                if (peak > budget_bytes) return .{
                    .outcome = .{ .over_budget = .{ .reason = .over_budget, .peak_rss_bytes = peak, .budget_bytes = budget_bytes } },
                    .peak_rss_bytes = peak,
                };
            }

            const outcome: SingleWorkerOutcome = switch (term) {
                .exited => |code| if (code == 0) blk: {
                    const r = cfg.deserialize(buf.items, gpa) orelse break :blk SingleWorkerOutcome{ .crashed = {} };
                    break :blk SingleWorkerOutcome{ .ok = r };
                } else .crashed,
                .signal, .stopped, .unknown => .crashed,
            };
            return .{ .outcome = outcome, .peak_rss_bytes = peak_rss_bytes };
        }
    };
}

/// A pool whose tests hold memory in the ways a runaway compiler can.
const MemoryTestPool = struct {
    const budget_bytes = 128 * host_memory.mib;
    const held_bytes = 384 * host_memory.mib;

    const Behavior = enum {
        within_budget,
        /// Goes over the budget and exits at once with a passing result.
        spike,
        /// Goes over the budget and never finishes.
        runaway,
        /// Forks a process into a session of its own, which never finishes.
        runaway_descendant,
        killed_from_outside,
    };

    const Result = union(enum) {
        passed,
        crashed,
        timed_out,
        memory: MemoryFailure,
    };

    fn hold() void {
        const held = std.heap.page_allocator.alloc(u8, held_bytes) catch std.c._exit(1);
        @memset(held, 1);
        std.mem.doNotOptimizeAway(held.ptr);
    }

    fn holdForever() noreturn {
        hold();
        while (true) _ = std.c.poll(&.{}, 0, 1000);
    }

    fn runTest(_: std.Io, _: Allocator, behavior: Behavior, _: u64) Result {
        switch (behavior) {
            .within_budget => {},
            .spike => hold(),
            .runaway => holdForever(),
            .runaway_descendant => {
                const pid = fork() catch std.c._exit(1);
                if (pid == 0) {
                    _ = std.c.setsid();
                    holdForever();
                }
                _ = waitpid(pid, 0);
            },
            .killed_from_outside => _ = std.c.raise(posix.SIG.KILL),
        }
        return .passed;
    }

    fn serialize(fd: posix.fd_t, _: Result) void {
        writeAll(fd, "P");
    }

    fn deserialize(buf: []const u8, _: Allocator) ?Result {
        return if (std.mem.eql(u8, buf, "P")) .passed else null;
    }

    fn stabilize(_: Allocator, result: Result) Result {
        return result;
    }

    fn getName(behavior: Behavior) []const u8 {
        return @tagName(behavior);
    }

    fn processBytes(_: Behavior) u64 {
        return budget_bytes;
    }

    fn memoryFailureResult(_: Allocator, failure: MemoryFailure) Result {
        return .{ .memory = failure };
    }

    const Pool = ProcessPool(Behavior, Result, .{
        .runTest = &runTest,
        .serialize = &serialize,
        .serializeStreamed = &serialize,
        .deserialize = &deserialize,
        .default_result = .crashed,
        .timeout_result = .timed_out,
        .stabilizeResult = &stabilize,
        .getName = &getName,
        .memory_budget = .{ .processBytes = &processBytes, .memoryFailureResult = &memoryFailureResult },
    });

    fn run(behavior: Behavior) struct { Result, PoolSpan } {
        var results = [_]Result{.crashed};
        var spans = [_]?PoolSpan{null};
        Pool.runWithSpans(std.testing.io, &.{behavior}, &results, &spans, 1, 60_000, std.testing.allocator, null, .{});
        return .{ results[0], spans[0].? };
    }
};

test "a process pool passes a test within its memory budget and records its peak" {
    if (!has_fork) return error.SkipZigTest;
    const result, const span = MemoryTestPool.run(.within_budget);
    try std.testing.expectEqual(MemoryTestPool.Result.passed, result);
    try std.testing.expect(span.peak_rss_bytes.? > 0);
    try std.testing.expect(span.peak_rss_bytes.? <= MemoryTestPool.budget_bytes);
}

test "a process pool fails a test that went over its memory budget, with the peak" {
    if (!has_fork) return error.SkipZigTest;
    inline for (.{ .spike, .runaway }) |behavior| {
        const result, const span = MemoryTestPool.run(behavior);
        try std.testing.expectEqual(.over_budget, result.memory.reason);
        try std.testing.expect(result.memory.peak_rss_bytes > MemoryTestPool.budget_bytes);
        try std.testing.expectEqual(result.memory.peak_rss_bytes, span.peak_rss_bytes.?);
    }
}

test "a process pool stops a test's descendant that goes over the memory budget" {
    // These hosts state a process's children (see `host_memory.largestInTree`).
    if (builtin.os.tag != .linux and builtin.os.tag != .macos) return error.SkipZigTest;
    const result, _ = MemoryTestPool.run(.runaway_descendant);
    try std.testing.expectEqual(.over_budget, result.memory.reason);
}

test "a process pool names a kill it did not send as a memory failure of the host" {
    if (!has_fork) return error.SkipZigTest;
    const result, _ = MemoryTestPool.run(.killed_from_outside);
    try std.testing.expectEqual(.killed_by_host, result.memory.reason);
}

test "a memory failure states the peak and the budget" {
    const text = try std.fmt.allocPrint(std.testing.allocator, "{f}", .{MemoryFailure{
        .reason = .over_budget,
        .peak_rss_bytes = 1500 * host_memory.mib,
        .budget_bytes = 1024 * host_memory.mib,
    }});
    defer std.testing.allocator.free(text);
    try std.testing.expectEqualStrings("over the memory budget: its largest process reached a peak RSS of 1500 MiB, and the budget is 1024 MiB", text);
}

/// Send the forked child's stderr to `<dir>/child_<index>.log`.
fn redirectChildStderr(dir: []const u8, test_idx: usize) void {
    var path_buf: [std.fs.max_path_bytes]u8 = undefined;
    const path = std.mem.printSentinel(&path_buf, "{s}/child_{d}.log", .{ dir, test_idx }, 0) catch return;
    const fd = std.c.open(path.ptr, .{ .ACCMODE = .WRONLY, .CREAT = true, .TRUNC = true }, @as(std.c.mode_t, 0o644));
    if (fd < 0) return;
    _ = std.c.dup2(fd, posix.STDERR_FILENO);
    _ = std.c.close(fd);
}

/// Replace the child's segfault and bus-error handling so a crashed child
/// stays alive for a debugger instead of dying with a trace.
fn installFreezeOnCrash() void {
    if (comptime builtin.os.tag != .linux) return;
    const action = posix.Sigaction{
        .handler = .{ .sigaction = freezeOnCrash },
        .mask = posix.sigemptyset(),
        .flags = posix.SA.SIGINFO,
    };
    posix.sigaction(.SEGV, &action, null);
    posix.sigaction(.BUS, &action, null);
}

fn freezeOnCrash(sig: posix.SIG, info: *const posix.siginfo_t, _: ?*anyopaque) callconv(.c) void {
    const linux = std.os.linux;
    // PR_SET_PTRACER with PR_SET_PTRACER_ANY, so `gdb -p` works even when
    // Yama restricts ptrace to descendants.
    _ = linux.prctl(0x59616d61, std.math.maxInt(usize), 0, 0, 0);
    // `si_code` distinguishes a page fault at `addr` (SEGV_MAPERR/ACCERR) from
    // a general-protection fault the kernel reports with SI_KERNEL (128) and
    // address zero. The handler runs on the CPU that took the fault.
    var cpu: usize = 0;
    _ = linux.getcpu(&cpu, null);
    var buf: [192]u8 = undefined;
    const message = std.fmt.bufPrint(&buf, "\n[child] frozen after crash, pid={d} signo={d} si_code={d} addr=0x{x} cpu={d}\n", .{
        linux.getpid(),
        @backingInt(sig),
        info.code,
        @intFromPtr(info.fields.sigfault.addr),
        cpu,
    }) catch "[child] frozen after crash\n";
    _ = linux.write(posix.STDERR_FILENO, message.ptr, message.len);
    while (true) {
        const nap = linux.timespec{ .sec = 1000, .nsec = 0 };
        _ = linux.nanosleep(&nap, null);
    }
}

/// Fails exactly one allocation request in a child: the requested index, or
/// a random one drawn log-uniformly from 1..2^23 so early and late requests
/// are equally likely to be chosen across a suite.
const AllocationFailureInjector = struct {
    inner: Allocator,
    count: usize = 0,
    target: usize,
    test_idx: usize,

    fn init(inner: Allocator, fail_alloc: ChildDebugOptions.FailAlloc, test_idx: usize) AllocationFailureInjector {
        const target: usize = switch (fail_alloc) {
            .index => |index| index,
            .random => random: {
                const pid: u64 = @intCast(std.c.getpid());
                var prng = std.Random.DefaultPrng.init(monotonicNs() ^ (pid << 32));
                break :random @intFromFloat(@exp2(prng.random().float(f64) * 23.0));
            },
        };
        std.debug.print("[child] test={d} fail_alloc={d}\n", .{ test_idx, target });
        return .{ .inner = inner, .target = target, .test_idx = test_idx };
    }

    fn allocator(self: *AllocationFailureInjector) Allocator {
        return .{ .ptr = self, .vtable = &vtable };
    }

    const vtable: Allocator.VTable = .{ .alloc = alloc, .resize = resize, .remap = remap, .free = free };

    /// Count one request; true exactly for the request that must fail.
    fn shouldFail(self: *AllocationFailureInjector) bool {
        self.count += 1;
        if (self.count != self.target) return false;
        std.debug.print("[child] test={d} fail_alloc={d} fired\n", .{ self.test_idx, self.target });
        return true;
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *AllocationFailureInjector = @ptrCast(@alignCast(ctx));
        if (self.shouldFail()) return null;
        return self.inner.rawAlloc(len, alignment, ret_addr);
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *AllocationFailureInjector = @ptrCast(@alignCast(ctx));
        if (new_len > memory.len and self.shouldFail()) return false;
        return self.inner.rawResize(memory, alignment, new_len, ret_addr);
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *AllocationFailureInjector = @ptrCast(@alignCast(ctx));
        if (new_len > memory.len and self.shouldFail()) return null;
        return self.inner.rawRemap(memory, alignment, new_len, ret_addr);
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *AllocationFailureInjector = @ptrCast(@alignCast(ctx));
        self.inner.rawFree(memory, alignment, ret_addr);
    }
};
