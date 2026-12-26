//! Utilities for CLI tests using the actual roc binary.

const std = @import("std");
const builtin = @import("builtin");
const windows_job = @import("test_harness").windows_job;

fn milliTimestamp(io: std.Io) i64 {
    return std.Io.Timestamp.now(io, .awake).toMilliseconds();
}

var next_test_dir_id: std.atomic.Value(u32) = std.atomic.Value(u32).init(0);

/// Default timeout for CLI test child processes that would otherwise run unbounded.
pub const default_child_timeout_ms: u64 = 5 * std.time.ms_per_min;

/// Absolute cache directory paths reserved for a single CLI test subprocess.
pub const IsolatedCacheDirs = struct {
    /// The reserved tree that contains the three directories below. Kept so the
    /// whole thing can be deleted again; without it there was nothing to pass to
    /// deleteTree and these trees accumulated, one per subprocess, forever.
    root: []u8,
    roc_cache_dir: []u8,
    zig_local_cache_dir: []u8,
    /// Persistent-install root, exported as ROC_INSTALL_DIR so `roc install`
    /// state never leaks between tests or into the developer's real installs.
    install_dir: []u8,
    /// Per-subprocess temp dir; see TestProcessDirs.temp_dir for why this must
    /// be isolated from the shared system temp dir.
    temp_dir: []u8,

    pub fn deinit(self: IsolatedCacheDirs, allocator: std.mem.Allocator) void {
        allocator.free(self.temp_dir);
        allocator.free(self.install_dir);
        allocator.free(self.zig_local_cache_dir);
        allocator.free(self.roc_cache_dir);
        allocator.free(self.root);
    }
};

/// Absolute paths reserved for one CLI test job.
pub const TestProcessDirs = struct {
    roc_cache_dir: []u8,
    zig_local_cache_dir: []u8,
    /// Persistent-install root, exported as ROC_INSTALL_DIR; see
    /// IsolatedCacheDirs.install_dir.
    install_dir: []u8,
    /// Per-job temp dir, exported as TEMP/TMP/TMPDIR to the roc subprocess so
    /// anything it or its tools write to the system temp dir stays isolated
    /// per job. Roc's own scratch dirs live under `roc_cache_dir`, so they are
    /// already per job. See putIsolatedTempEnv.
    temp_dir: []u8,
    work_dir: []u8,

    pub fn deinit(self: TestProcessDirs, allocator: std.mem.Allocator) void {
        allocator.free(self.work_dir);
        allocator.free(self.temp_dir);
        allocator.free(self.install_dir);
        allocator.free(self.zig_local_cache_dir);
        allocator.free(self.roc_cache_dir);
    }
};

/// Export TEMP/TMP (Windows) and TMPDIR (POSIX) so whatever a roc subprocess
/// writes to the system temp dir lands under `temp_dir` instead of the shared
/// one, keeping concurrent test jobs' temp files disjoint.
pub fn putIsolatedTempEnv(env_map: *std.process.Environ.Map, temp_dir: []const u8) std.mem.Allocator.Error!void {
    if (builtin.os.tag == .windows) {
        try env_map.put("TEMP", temp_dir);
        try env_map.put("TMP", temp_dir);
    } else {
        try env_map.put("TMPDIR", temp_dir);
    }
}

/// Absolute path to the declared compiler artifact used by CLI tests.
pub const roc_binary_path = buildOutputPath(@import("fixture_options").roc_binary_build_path);

/// Absolute path to a build output. Zig names an output relative to the build
/// runner's directory, while tests run in prepared fixture roots.
pub fn buildOutputPath(comptime path: []const u8) []const u8 {
    if (comptime std.fs.path.isAbsolute(path)) return path;
    return @import("fixture_options").build_root ++ "/" ++ path;
}

/// Errors that can occur while setting up a temporary CLI test directory.
pub const TestDirError = std.mem.Allocator.Error || std.Io.Dir.CreateDirPathError || std.Io.Dir.CreateDirError || std.Io.Dir.RealPathFileAllocError;
/// Errors that can occur while waiting for child process output in tests.
pub const ChildTimeoutError = std.mem.Allocator.Error || std.process.SpawnError || std.Thread.SpawnError || std.process.Child.WaitError || std.Io.File.MultiReader.UnendingError || windows_job.Error || error{
    StreamTooLong,
    Timeout,
    WriteFailed,
};
/// Errors that can occur while constructing test environment variables.
pub const EnvMapError = TestDirError || std.mem.Allocator.Error;
/// Errors that can occur while running a Roc CLI test command.
pub const RocRunError = TestDirError || EnvMapError || ChildTimeoutError;
/// Errors that can occur while validating CLI test results.
pub const ResultCheckError = error{
    MemoryError,
    RunFailed,
    SegFault,
    TestFailed,
    UnexpectedSuccess,
};

/// The absolute directory every test writes its scratch files under. The
/// working directory is the prepared fixture tree, which tests only read; the
/// process that runs the tests names this directory (`--scratch-root` for the
/// CLI runner, `--roc-scratch-root` for Zig test binaries).
pub fn scratchRoot() []const u8 {
    return @import("root").rocTestScratchRoot();
}

/// A `std.testing.TmpDir` under `scratchRoot()` rather than under the working
/// directory's `.zig-cache`.
pub fn tmpDir(io: std.Io) std.testing.TmpDir {
    var random_bytes: [12]u8 = undefined;
    io.random(&random_bytes);
    var sub_path: @FieldType(std.testing.TmpDir, "sub_path") = undefined;
    _ = std.base64.url_safe.Encoder.encode(&sub_path, &random_bytes);
    var root = std.Io.Dir.cwd().createDirPathOpen(io, scratchRoot(), .{}) catch
        @panic("unable to make tmp dir for testing: unable to open the scratch root");
    defer root.close(io);
    const parent_dir = root.createDirPathOpen(io, "tmp", .{}) catch
        @panic("unable to make tmp dir for testing: unable to make the scratch tmp dir");
    const dir = parent_dir.createDirPathOpen(io, &sub_path, .{}) catch
        @panic("unable to make tmp dir for testing: unable to make the tmp dir");
    return .{ .dir = dir, .parent_dir = parent_dir, .sub_path = sub_path };
}

fn reserveUniqueTestDir(io: std.Io, allocator: std.mem.Allocator, namespace: []const u8) TestDirError![]u8 {
    const cache_parent = try std.fs.path.join(allocator, &.{ scratchRoot(), namespace });
    defer allocator.free(cache_parent);

    try std.Io.Dir.cwd().createDirPath(io, cache_parent);

    while (true) {
        const cache_dir_id = next_test_dir_id.fetchAdd(1, .monotonic);
        // Zig 0.16 removed std.time.nanoTimestamp and std.crypto.random. This is
        // test code, so seed a PRNG from the test seed mixed with the per-call
        // monotonic counter to produce a unique-ish temp-dir suffix.
        var prng = std.Random.DefaultPrng.init(@as(u64, std.testing.random_seed) ^ cache_dir_id);
        const random = prng.random().int(u64);
        // Keep the leaf short: on Windows the compiled test executables live
        // several directories below it, and the total path must stay under
        // MAX_PATH (260), which the scratch root's own prefix already uses up.
        const cache_leaf = try std.fmt.allocPrint(allocator, "{d}-{x:0>8}", .{
            cache_dir_id,
            @as(u32, @truncate(random)),
        });
        defer allocator.free(cache_leaf);

        const cache_root_rel = try std.fs.path.join(allocator, &.{ cache_parent, cache_leaf });
        errdefer allocator.free(cache_root_rel);

        std.Io.Dir.cwd().createDir(io, cache_root_rel, .default_dir) catch |err| switch (err) {
            error.PathAlreadyExists => {
                allocator.free(cache_root_rel);
                continue;
            },
            error.PermissionDenied,
            error.SystemResources,
            error.Unexpected,
            error.DiskQuota,
            error.NoSpaceLeft,
            error.AccessDenied,
            error.NoDevice,
            error.Canceled,
            error.SymLinkLoop,
            error.LinkQuotaExceeded,
            error.FileNotFound,
            error.NotDir,
            error.ReadOnlyFileSystem,
            error.NetworkNotFound,
            error.NameTooLong,
            error.BadPathName,
            => return err,
        };

        return cache_root_rel;
    }
}

/// Result of executing a Roc command during testing.
/// Contains the captured output streams and process termination status.
pub const RocResult = struct {
    stdout: []u8,
    stderr: []u8,
    term: std.process.Child.Term,
};

/// What a child process gets as its stdout. The output is captured either way.
pub const ChildStdout = enum {
    pipe,
    /// A pipe whose write end is non-blocking and whose reader starts late, so
    /// a child that writes more than the pipe holds finds it full. POSIX only.
    slow_nonblocking_pipe,
};

/// Options for running a child process from CLI integration tests.
pub const ChildRunOptions = struct {
    cwd: ?[]const u8 = null,
    env_map: ?*const std.process.Environ.Map = null,
    max_output_bytes: usize = 10 * 1024 * 1024,
    sample_stacks_on_timeout: bool = true,
    stdin: ?[]const u8 = null,
    stdout: ChildStdout = .pipe,
    timeout_ms: u64 = default_child_timeout_ms,
};

/// How long the reader of a `slow_nonblocking_pipe` leaves the child's output
/// unread after its first bytes arrive.
const slow_reader_delay_ms = 1_000;

/// Creates a pipe whose write end is non-blocking. Neither end is inherited
/// by child processes except as a stream passed to one explicitly.
fn nonblockingWritePipe() error{SystemResources}![2]std.posix.fd_t {
    var fds: [2]std.posix.fd_t = undefined;
    if (std.c.pipe(&fds) != 0) return error.SystemResources;
    errdefer for (fds) |fd| {
        _ = std.c.close(fd);
    };
    for (fds) |fd| {
        if (std.c.fcntl(fd, std.c.F.SETFD, @as(c_int, std.c.FD_CLOEXEC)) == -1) return error.SystemResources;
    }
    const flags = std.c.fcntl(fds[1], std.c.F.GETFL);
    if (flags == -1) return error.SystemResources;
    const nonblocking: c_int = @bitCast(std.posix.O{ .NONBLOCK = true });
    if (std.c.fcntl(fds[1], std.c.F.SETFL, flags | nonblocking) == -1) return error.SystemResources;
    return fds;
}

/// Waits until the child has written to `fd` or closed it, for at most
/// `timeout_ms`, then leaves it unread for `slow_reader_delay_ms`.
fn delaySlowReader(io: std.Io, fd: std.posix.fd_t, timeout_ms: u64) void {
    var fds = [_]std.posix.pollfd{.{ .fd = fd, .events = std.posix.POLL.IN, .revents = 0 }};
    _ = std.posix.poll(&fds, std.math.lossyCast(i32, timeout_ms)) catch {};
    std.Io.sleep(io, std.Io.Duration.fromMilliseconds(slow_reader_delay_ms), .awake) catch {};
}

fn terminateChildGroup(job: windows_job.Handle, child_id: std.process.Child.Id) void {
    switch (builtin.os.tag) {
        .windows => windows_job.terminate(job, 1),
        .wasi => {},
        .wiiu,
        .@"switch",
        .gba,
        .psx,
        .tios,
        .ashetos,
        .freestanding,
        .other,
        .contiki,
        .fuchsia,
        .hermit,
        .managarm,
        .haiku,
        .hurd,
        .illumos,
        .plan9,
        .rtems,
        .serenity,
        .dragonfly,
        .driverkit,
        .ios,
        .maccatalyst,
        .tvos,
        .visionos,
        .watchos,
        .uefi,
        .linux,
        .freebsd,
        .openbsd,
        .netbsd,
        .macos,
        .@"3ds",
        .ps3,
        .ps4,
        .ps5,
        .psp,
        .vita,
        .emscripten,
        .amdhsa,
        .amdpal,
        .cuda,
        .mesa3d,
        .nvcl,
        .opencl,
        .opengl,
        .vulkan,
        => {
            const pid: std.posix.pid_t = child_id;
            std.posix.kill(-pid, std.posix.SIG.KILL) catch {
                std.posix.kill(pid, std.posix.SIG.KILL) catch {};
            };
        },
    }
}

fn appendTimeoutMessage(
    allocator: std.mem.Allocator,
    stderr: *std.ArrayList(u8),
    argv: []const []const u8,
    timeout_ms: u64,
    stacks: ?[]const u8,
) (std.mem.Allocator.Error || error{WriteFailed})!void {
    var aw: std.Io.Writer.Allocating = .fromArrayList(allocator, stderr);
    defer stderr.* = aw.toArrayList();
    try aw.writer.print(
        "\nstuck: child command timed out after {d}ms:",
        .{timeout_ms},
    );
    for (argv) |arg| {
        try aw.writer.print(" {s}", .{arg});
    }
    try aw.writer.writeAll("\n");
    if (stacks) |text| {
        if (text.len != 0) {
            try aw.writer.writeAll("stuck: sampled stacks of the timed-out child:\n");
            try aw.writer.writeAll(text);
            try aw.writer.writeAll("\n");
        }
    }
}

/// Sample where a process is stuck, best effort.
///
/// Returns null when no sampler is available or it fails: a timeout report is
/// still worth printing without one. The sampler gets its own short watchdog
/// so a wedged sampler cannot hold up the kill.
fn sampleChildStacks(
    io: std.Io,
    allocator: std.mem.Allocator,
    child_id: std.process.Child.Id,
) ?[]u8 {
    if (comptime builtin.os.tag == .windows) return null;
    const pid: std.posix.pid_t = child_id;
    var pid_buffer: [32]u8 = undefined;
    const pid_text = std.fmt.bufPrint(&pid_buffer, "{d}", .{pid}) catch return null;

    // One entry per sampler to try, in order of preference for this OS.
    const candidates: []const []const []const u8 = if (comptime builtin.os.tag == .macos)
        &.{
            &.{ "/usr/bin/sample", pid_text, "2", "-mayDie" },
        }
    else if (comptime builtin.os.tag == .linux)
        &.{
            &.{ "eu-stack", "-p", pid_text },
            &.{ "gdb", "-p", pid_text, "-batch", "-ex", "thread apply all bt" },
        }
    else
        &.{};

    for (candidates) |argv| {
        // A full sample of a large process runs to several megabytes, so the
        // capture limit has to be generous even though only the head of the
        // call graph is worth printing.
        const result = runChildWithTimeout(io, allocator, argv, .{
            .timeout_ms = 60_000,
            .max_output_bytes = 64 << 20,
            // The sampler already exists to diagnose another timeout. If it
            // wedges, kill it without recursively starting another sampler.
            .sample_stacks_on_timeout = false,
        }) catch continue;
        allocator.free(result.stderr);
        if (result.stdout.len != 0) {
            defer allocator.free(result.stdout);
            return allocator.dupe(u8, headOfCallGraph(result.stdout)) catch null;
        }
        allocator.free(result.stdout);
    }
    return null;
}

/// The part of a sampler report worth putting in a CI log: the call graph, cut
/// off once it has shown enough to identify where the process is stuck.
fn headOfCallGraph(report: []const u8) []const u8 {
    const max_lines = 200;
    const start = if (std.mem.find(u8, report, "Call graph:")) |index| index else 0;
    const tail = report[start..];
    var end: usize = 0;
    var lines: usize = 0;
    while (lines < max_lines) : (lines += 1) {
        const newline = std.mem.findScalarPos(u8, tail, end, '\n') orelse return tail;
        end = newline + 1;
    }
    return tail[0..end];
}

/// Run a child process with captured output and a watchdog timeout.
///
/// Uses the module-level `io` (the threaded IO usable for spawning child
/// processes in tests). Preserves the process-group kill semantics from the
/// original implementation so timed-out children take their descendants with
/// them.
pub fn runChildWithTimeout(
    io: std.Io,
    allocator: std.mem.Allocator,
    argv: []const []const u8,
    options: ChildRunOptions,
) ChildTimeoutError!std.process.RunResult {
    const Watch = struct {
        job: windows_job.Handle,
        child_id: std.process.Child.Id,
        io: std.Io,
        allocator: std.mem.Allocator,
        timeout_ms: u64,
        sample_stacks_on_timeout: bool,
        timed_out: std.atomic.Value(bool),
        done: std.atomic.Value(bool),
        /// Where the timed-out child was stuck, sampled just before it was
        /// killed. Written only by the watch thread and read only after it is
        /// joined, so the join is the ordering edge.
        stacks: ?[]u8,

        fn run(self: *@This()) void {
            if (self.timeout_ms == 0) return;
            const start_ms = milliTimestamp(self.io);
            while (!self.done.load(.acquire)) {
                std.Io.sleep(self.io, std.Io.Duration.fromMilliseconds(100), .awake) catch {};
                if (self.done.load(.acquire)) return;

                const elapsed_ms: u64 = @intCast(@max(0, milliTimestamp(self.io) - start_ms));
                if (elapsed_ms >= self.timeout_ms) {
                    self.timed_out.store(true, .release);
                    // A killed child leaves no evidence of what it was doing.
                    // Sample it first: a hang that only reproduces on CI is
                    // otherwise undiagnosable from the log alone.
                    if (self.sample_stacks_on_timeout) {
                        self.stacks = sampleChildStacks(self.io, self.allocator, self.child_id);
                    }
                    // Sampling can take long enough for the child to finish on
                    // its own. child.wait publishes that completion before it
                    // joins this thread, so do not signal a now-stale id.
                    if (self.done.load(.acquire)) return;
                    terminateChildGroup(self.job, self.child_id);
                    return;
                }
            }
        }

        fn stopAndJoin(self: *@This(), thread: *?std.Thread) void {
            self.done.store(true, .release);
            if (thread.*) |running_thread| {
                running_thread.join();
                thread.* = null;
            }
        }
    };

    const child_job = if (comptime builtin.os.tag == .windows)
        try windows_job.create()
    else {};
    defer if (comptime builtin.os.tag == .windows) windows_job.close(child_job);

    const slow_pipe: ?[2]std.posix.fd_t = switch (options.stdout) {
        .pipe => null,
        .slow_nonblocking_pipe => if (comptime builtin.os.tag == .windows)
            @panic("slow_nonblocking_pipe requires POSIX pipes")
        else
            try nonblockingWritePipe(),
    };
    var slow_pipe_owned = slow_pipe != null;
    errdefer if (comptime builtin.os.tag != .windows) {
        if (slow_pipe_owned) for (slow_pipe.?) |fd| {
            _ = std.c.close(fd);
        };
    };

    var child = try std.process.spawn(io, .{
        .argv = argv,
        .stdin = if (options.stdin == null) .ignore else .pipe,
        .stdout = if (slow_pipe) |fds| .{ .file = .{ .handle = fds[1], .flags = .{ .nonblocking = true } } } else .pipe,
        .stderr = .pipe,
        .cwd = if (options.cwd) |path| .{ .path = path } else .inherit,
        .environ_map = options.env_map,
        // On Windows, do not let the process run until it belongs to its Job
        // Object. Otherwise it could spawn an untracked descendant in the
        // gap between CreateProcess and AssignProcessToJobObject.
        .start_suspended = builtin.os.tag == .windows,
        // Put the child in its own process group so the watchdog can signal
        // the whole group (child + any grandchildren) on timeout.
        .pgid = switch (builtin.os.tag) {
            .windows, .wasi => null,
            .wiiu,
            .@"switch",
            .gba,
            .psx,
            .tios,
            .ashetos,
            .freestanding,
            .other,
            .contiki,
            .fuchsia,
            .hermit,
            .managarm,
            .haiku,
            .hurd,
            .illumos,
            .plan9,
            .rtems,
            .serenity,
            .dragonfly,
            .driverkit,
            .ios,
            .maccatalyst,
            .tvos,
            .visionos,
            .watchos,
            .uefi,
            .linux,
            .freebsd,
            .openbsd,
            .netbsd,
            .macos,
            .@"3ds",
            .ps3,
            .ps4,
            .ps5,
            .psp,
            .vita,
            .emscripten,
            .amdhsa,
            .amdpal,
            .cuda,
            .mesa3d,
            .nvcl,
            .opencl,
            .opengl,
            .vulkan,
            => 0,
        },
    });
    errdefer child.kill(io);

    if (comptime builtin.os.tag != .windows) {
        if (slow_pipe) |fds| {
            // Only the child holds the write end from here on, so its exit
            // ends the stream. `child` owns and closes the read end.
            _ = std.c.close(fds[1]);
            child.stdout = .{ .handle = fds[0], .flags = .{ .nonblocking = false } };
            slow_pipe_owned = false;
        }
    }

    if (comptime builtin.os.tag == .windows) {
        try windows_job.assign(child_job, child.id.?);
        try windows_job.resumeChild(&child);
    }

    // The watchdog signals the child's process group; it needs the child id.
    const child_pid: ?std.process.Child.Id = child.id;
    var child_reaped = false;
    // Any error before child.wait succeeds must terminate the entire group.
    // This runs after the watchdog's deferred join and before child.kill reaps
    // the leader, so child_pid still identifies the group created above.
    errdefer if (!child_reaped) {
        if (child_pid) |pid| terminateChildGroup(child_job, pid);
    };

    var watch = Watch{
        .job = child_job,
        .child_id = child_pid orelse undefined,
        .io = io,
        .allocator = allocator,
        .timeout_ms = if (child_pid == null) 0 else options.timeout_ms,
        .sample_stacks_on_timeout = options.sample_stacks_on_timeout,
        .timed_out = std.atomic.Value(bool).init(false),
        .done = std.atomic.Value(bool).init(false),
        .stacks = null,
    };
    var watch_thread: ?std.Thread = if (watch.timeout_ms == 0)
        null
    else
        try std.Thread.spawn(.{}, Watch.run, .{&watch});
    defer {
        watch.stopAndJoin(&watch_thread);
        if (watch.stacks) |stacks| allocator.free(stacks);
    }

    if (options.stdin) |stdin_input| {
        child.stdin.?.writeStreamingAll(io, stdin_input) catch {};
        child.stdin.?.close(io);
        child.stdin = null;
    }

    if (comptime builtin.os.tag != .windows) {
        if (options.stdout == .slow_nonblocking_pipe) delaySlowReader(io, child.stdout.?.handle, options.timeout_ms);
    }

    var multi_reader_buffer: std.Io.File.MultiReader.Buffer(2) = undefined;
    var multi_reader: std.Io.File.MultiReader = undefined;
    multi_reader.init(allocator, io, multi_reader_buffer.toStreams(), &.{ child.stdout.?, child.stderr.? });
    defer multi_reader.deinit();

    const stdout_reader = multi_reader.reader(0);
    const stderr_reader = multi_reader.reader(1);

    while (multi_reader.fill(64, .none)) |_| {
        if (stdout_reader.buffered().len > options.max_output_bytes) return error.StreamTooLong;
        if (stderr_reader.buffered().len > options.max_output_bytes) return error.StreamTooLong;
    } else |err| switch (err) {
        error.EndOfStream => {},
        error.Canceled,
        error.ConcurrencyUnavailable,
        error.Timeout,
        => |stream_error| return stream_error,
    }
    try multi_reader.checkAnyError();

    const term = try child.wait(io);
    child_reaped = true;
    // child.wait invalidates the raw child id. Publish completion and join the
    // only writer before reading its sampled-stack result.
    watch.stopAndJoin(&watch_thread);

    var stdout: std.ArrayList(u8) = .fromOwnedSlice(try multi_reader.toOwnedSlice(0));
    errdefer stdout.deinit(allocator);
    var stderr: std.ArrayList(u8) = .fromOwnedSlice(try multi_reader.toOwnedSlice(1));
    errdefer stderr.deinit(allocator);

    if (watch.timed_out.load(.acquire)) {
        try appendTimeoutMessage(allocator, &stderr, argv, options.timeout_ms, watch.stacks);
    }

    return .{
        .stdout = try stdout.toOwnedSlice(allocator),
        .stderr = try stderr.toOwnedSlice(allocator),
        .term = term,
    };
}

/// Create unique Roc and Zig local cache directories for one CLI test subprocess.
pub fn createIsolatedTestCacheDirs(io: std.Io, allocator: std.mem.Allocator) TestDirError!IsolatedCacheDirs {
    const cache_root_rel = try reserveUniqueTestDir(io, allocator, "cache");
    defer allocator.free(cache_root_rel);

    const roc_cache_rel = try std.fs.path.join(allocator, &.{ cache_root_rel, "roc-cache" });
    defer allocator.free(roc_cache_rel);
    try std.Io.Dir.cwd().createDirPath(io, roc_cache_rel);

    const zig_local_cache_rel = try std.fs.path.join(allocator, &.{ cache_root_rel, "zig-local-cache" });
    defer allocator.free(zig_local_cache_rel);
    try std.Io.Dir.cwd().createDirPath(io, zig_local_cache_rel);

    const install_rel = try std.fs.path.join(allocator, &.{ cache_root_rel, "roc-install" });
    defer allocator.free(install_rel);
    try std.Io.Dir.cwd().createDirPath(io, install_rel);

    const temp_rel = try std.fs.path.join(allocator, &.{ cache_root_rel, "tmp" });
    defer allocator.free(temp_rel);
    try std.Io.Dir.cwd().createDirPath(io, temp_rel);

    return .{
        .root = try allocator.dupe(u8, cache_root_rel),
        .roc_cache_dir = try allocator.dupe(u8, roc_cache_rel),
        .zig_local_cache_dir = try allocator.dupe(u8, zig_local_cache_rel),
        .install_dir = try allocator.dupe(u8, install_rel),
        .temp_dir = try allocator.dupe(u8, temp_rel),
    };
}

/// Remove the per-subprocess cache tree reserved by createIsolatedTestCacheDirs.
///
/// Unlike the work dir, this is cleaned *unconditionally* rather than only on
/// pass. Three reasons:
///
///   - It holds a private roc module cache and Zig local cache. Nothing in it
///     is read by a human triaging a failure; the artifacts that are (compiled
///     app, copied sources, watch inputs) live in the work dir, whose
///     preserve-on-failure policy is deliberately left alone.
///   - The scope that owns one of these trees is a single subprocess, which
///     cannot see the test's verdict.
///   - Keying it on the child's exit code would be actively wrong: many CLI
///     cases assert a *non-zero* exit, so that rule would preserve a tree for
///     most passing tests and delete it for failing ones.
///
/// Deletes the root rather than the three children, so the leaf directory goes
/// too and the reservation counter stays honest.
pub fn cleanupTestCacheDirs(io: std.Io, dirs: IsolatedCacheDirs) void {
    std.Io.Dir.cwd().deleteTree(io, dirs.root) catch {};
}

/// Create unique Roc cache, Zig local cache, and work directories for one CLI test job.
pub fn createIsolatedTestDirs(io: std.Io, allocator: std.mem.Allocator) TestDirError!TestProcessDirs {
    const work_dir_rel = try reserveUniqueTestDir(io, allocator, "work");
    defer allocator.free(work_dir_rel);

    const roc_cache_rel = try std.fs.path.join(allocator, &.{ work_dir_rel, "roc-cache" });
    defer allocator.free(roc_cache_rel);
    try std.Io.Dir.cwd().createDirPath(io, roc_cache_rel);

    const zig_local_cache_rel = try std.fs.path.join(allocator, &.{ work_dir_rel, "zig-local-cache" });
    defer allocator.free(zig_local_cache_rel);
    try std.Io.Dir.cwd().createDirPath(io, zig_local_cache_rel);

    const install_rel = try std.fs.path.join(allocator, &.{ work_dir_rel, "roc-install" });
    defer allocator.free(install_rel);
    try std.Io.Dir.cwd().createDirPath(io, install_rel);

    const temp_rel = try std.fs.path.join(allocator, &.{ work_dir_rel, "tmp" });
    defer allocator.free(temp_rel);
    try std.Io.Dir.cwd().createDirPath(io, temp_rel);

    return .{
        .roc_cache_dir = try allocator.dupe(u8, roc_cache_rel),
        .zig_local_cache_dir = try allocator.dupe(u8, zig_local_cache_rel),
        .install_dir = try allocator.dupe(u8, install_rel),
        .temp_dir = try allocator.dupe(u8, temp_rel),
        .work_dir = try allocator.dupe(u8, work_dir_rel),
    };
}

/// Remove the per-job work directory for a passing CLI test.
pub fn cleanupTestWorkDir(io: std.Io, work_dir: []const u8) void {
    std.Io.Dir.cwd().deleteTree(io, work_dir) catch {};
}

/// An environment map for a test Roc subprocess, together with any scratch
/// directories that were reserved on its behalf.
///
/// The directories are bundled with the map rather than returned separately so
/// that a caller cannot take the environment and forget the cleanup: a single
/// `defer env.deinit(io, allocator)` releases both.
pub const IsolatedTestEnv = struct {
    env_map: std.process.Environ.Map,
    /// Null when the caller had already supplied all three cache variables, in
    /// which case nothing was reserved and there is nothing to remove.
    owned_cache: ?IsolatedCacheDirs,

    pub fn deinit(self: *IsolatedTestEnv, io: std.Io, allocator: std.mem.Allocator) void {
        self.env_map.deinit();
        if (self.owned_cache) |dirs| {
            cleanupTestCacheDirs(io, dirs);
            dirs.deinit(allocator);
        }
    }
};

/// Build an environment map for a test Roc subprocess.
/// Unless the caller already set them, this gives the subprocess unique Roc,
/// URL package, and Zig local cache roots.
///
/// Returns the reserved directories alongside the map so the caller can delete
/// them when the subprocess is done; see `IsolatedTestEnv`.
pub fn buildIsolatedTestEnvMap(
    io: std.Io,
    allocator: std.mem.Allocator,
    extra_env: ?*const std.process.Environ.Map,
) EnvMapError!IsolatedTestEnv {
    // In Zig 0.16, Environ.Block is GlobalBlock on Windows (read from PEB on use) and
    // PosixBlock on POSIX (must point at std.c.environ).
    const environ: std.process.Environ = if (builtin.os.tag == .windows) .{
        .block = .global,
    } else blk: {
        const env_ptr: [*:null]const ?[*:0]const u8 = @ptrCast(std.c.environ);
        break :blk .{ .block = .{ .slice = std.mem.sliceTo(env_ptr, null) } };
    };
    var env_map = try environ.createMap(allocator);
    errdefer env_map.deinit();

    if (extra_env) |extra| {
        var it = extra.iterator();
        while (it.next()) |entry| {
            try env_map.put(entry.key_ptr.*, entry.value_ptr.*);
        }
    }

    if (env_map.get("ROC_CACHE_DIR") == null or
        env_map.get("XDG_CACHE_HOME") == null or
        env_map.get("ZIG_LOCAL_CACHE_DIR") == null or
        env_map.get("ROC_INSTALL_DIR") == null)
    {
        const cache_dirs = try createIsolatedTestCacheDirs(io, allocator);
        errdefer {
            cleanupTestCacheDirs(io, cache_dirs);
            cache_dirs.deinit(allocator);
        }

        if (env_map.get("ROC_CACHE_DIR") == null) {
            try env_map.put("ROC_CACHE_DIR", cache_dirs.roc_cache_dir);
        }

        if (env_map.get("XDG_CACHE_HOME") == null) {
            try env_map.put("XDG_CACHE_HOME", cache_dirs.roc_cache_dir);
        }

        if (env_map.get("ZIG_LOCAL_CACHE_DIR") == null) {
            try env_map.put("ZIG_LOCAL_CACHE_DIR", cache_dirs.zig_local_cache_dir);
        }

        if (env_map.get("ROC_INSTALL_DIR") == null) {
            try env_map.put("ROC_INSTALL_DIR", cache_dirs.install_dir);
        }

        // Isolate the temp dir too, so roc's background temp-cleanup thread
        // can't race other concurrent roc processes' temp files.
        try putIsolatedTempEnv(&env_map, cache_dirs.temp_dir);

        return .{ .env_map = env_map, .owned_cache = cache_dirs };
    }

    return .{ .env_map = env_map, .owned_cache = null };
}

fn runChild(
    io: std.Io,
    allocator: std.mem.Allocator,
    argv: []const []const u8,
    cwd_path: []const u8,
    extra_env: ?*const std.process.Environ.Map,
) RocRunError!RocResult {
    var env = try buildIsolatedTestEnvMap(io, allocator, extra_env);
    defer env.deinit(io, allocator);

    const result = try runChildWithTimeout(io, allocator, argv, .{
        .cwd = cwd_path,
        .env_map = &env.env_map,
        .max_output_bytes = 10 * 1024 * 1024, // 10MB
    });

    return RocResult{
        .stdout = result.stdout,
        .stderr = result.stderr,
        .term = result.term,
    };
}

/// Helper to run roc with arguments that don't require a test file
pub fn runRocCommand(io: std.Io, allocator: std.mem.Allocator, args: []const []const u8) RocRunError!RocResult {
    return runRocCommandWithEnv(io, allocator, args, null);
}

/// Run a roc CLI command with optional extra environment variables.
pub fn runRocCommandWithEnv(
    io: std.Io,
    allocator: std.mem.Allocator,
    args: []const []const u8,
    extra_env: ?*const std.process.Environ.Map,
) RocRunError!RocResult {
    // Resolve the prepared fixture root used for relative test paths.
    const cwd_path = try std.Io.Dir.cwd().realPathFileAlloc(io, ".", allocator);
    defer allocator.free(cwd_path);
    const roc_path = roc_binary_path;

    // Build argv: [roc_path, ...args]
    const argv = try std.mem.concat(allocator, []const u8, &.{
        &.{roc_path},
        args,
    });
    defer allocator.free(argv);

    return runChild(io, allocator, argv, cwd_path, extra_env);
}

/// Helper to set up and run roc with arbitrary arguments
pub fn runRoc(io: std.Io, allocator: std.mem.Allocator, args: []const []const u8, test_file_path: []const u8) RocRunError!RocResult {
    return runRocWithEnv(io, allocator, args, test_file_path, null);
}

/// Run roc on a test file with optional extra environment variables.
pub fn runRocWithEnv(
    io: std.Io,
    allocator: std.mem.Allocator,
    args: []const []const u8,
    test_file_path: []const u8,
    extra_env: ?*const std.process.Environ.Map,
) RocRunError!RocResult {
    // Resolve the prepared fixture root used for relative test paths.
    const cwd_path = try std.Io.Dir.cwd().realPathFileAlloc(io, ".", allocator);
    defer allocator.free(cwd_path);
    const roc_path = roc_binary_path;

    const test_file = if (std.fs.path.isAbsolute(test_file_path))
        try allocator.dupe(u8, test_file_path)
    else
        try std.fs.path.join(allocator, &.{ cwd_path, test_file_path });
    defer allocator.free(test_file);

    // Build argv: [roc_path, ...args, test_file]
    const argv = try std.mem.concat(allocator, []const u8, &.{
        &.{roc_path},
        args,
        &.{test_file},
    });
    defer allocator.free(argv);

    return runChild(io, allocator, argv, cwd_path, extra_env);
}

/// Runs a roc app with --test mode using the given IO spec.
/// Spec format: "0<stdin|1>stdout|2>stderr" (pipe-separated)
/// Returns success if the app's IO matches the spec exactly.
pub fn runRocTest(io: std.Io, allocator: std.mem.Allocator, roc_file: []const u8, spec: []const u8) RocRunError!RocResult {
    return runRocCommand(io, allocator, &.{ roc_file, "--test", spec });
}

/// Check if a run result indicates success (exit code 0).
/// Also checks for GPA memory errors in stderr.
pub fn checkSuccess(result: RocResult) ResultCheckError!void {
    if (std.mem.find(u8, result.stderr, "error(gpa):") != null) {
        std.debug.print("Memory error detected (GPA)\n", .{});
        std.debug.print("STDOUT: {s}\n", .{result.stdout});
        std.debug.print("STDERR: {s}\n", .{result.stderr});
        return error.MemoryError;
    }

    switch (result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("Run failed with exit code {}\n", .{code});
                std.debug.print("STDOUT: {s}\n", .{result.stdout});
                std.debug.print("STDERR: {s}\n", .{result.stderr});
                return error.RunFailed;
            }
        },
        .signal => |sig| {
            std.debug.print("Process terminated by signal: {}\n", .{sig});
            std.debug.print("STDOUT: {s}\n", .{result.stdout});
            std.debug.print("STDERR: {s}\n", .{result.stderr});
            return error.SegFault;
        },
        .stopped, .unknown => {
            std.debug.print("Run terminated abnormally: {}\n", .{result.term});
            std.debug.print("STDOUT: {s}\n", .{result.stdout});
            std.debug.print("STDERR: {s}\n", .{result.stderr});
            return error.RunFailed;
        },
    }
}

/// Check if a run result indicates failure (non-zero exit code).
/// Verifies the process exited cleanly with a non-zero code, NOT that it crashed.
pub fn checkFailure(result: RocResult) ResultCheckError!void {
    switch (result.term) {
        .exited => |code| {
            if (code == 0) {
                std.debug.print("ERROR: roc succeeded but we expected it to fail\n", .{});
                return error.UnexpectedSuccess;
            }
        },
        .signal => |sig| {
            std.debug.print("ERROR: Process crashed with signal {} (expected clean failure with non-zero exit code)\n", .{sig});
            std.debug.print("STDOUT: {s}\n", .{result.stdout});
            std.debug.print("STDERR: {s}\n", .{result.stderr});
            return error.SegFault;
        },
        .stopped, .unknown => {
            std.debug.print("ERROR: Process terminated abnormally: {} (expected clean failure with non-zero exit code)\n", .{result.term});
            std.debug.print("STDOUT: {s}\n", .{result.stdout});
            std.debug.print("STDERR: {s}\n", .{result.stderr});
            return error.RunFailed;
        },
    }
}

/// Check if a test mode run succeeded (exit code 0).
/// Also checks for GPA memory errors.
pub fn checkTestSuccess(result: RocResult) ResultCheckError!void {
    if (std.mem.find(u8, result.stderr, "error(gpa):") != null) {
        std.debug.print("Memory error detected (GPA)\n", .{});
        std.debug.print("STDERR: {s}\n", .{result.stderr});
        return error.MemoryError;
    }

    switch (result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("Test failed with exit code {}\n", .{code});
                std.debug.print("STDERR: {s}\n", .{result.stderr});
                return error.TestFailed;
            }
        },
        .signal => |sig| {
            std.debug.print("Process terminated by signal: {}\n", .{sig});
            std.debug.print("STDERR: {s}\n", .{result.stderr});
            return error.SegFault;
        },
        .stopped, .unknown => {
            std.debug.print("Test terminated abnormally: {}\n", .{result.term});
            std.debug.print("STDERR: {s}\n", .{result.stderr});
            return error.TestFailed;
        },
    }
}

/// Helper to run roc with stdin input (for REPL testing)
pub fn runRocWithStdin(io: std.Io, allocator: std.mem.Allocator, args: []const []const u8, stdin_input: []const u8) RocRunError!RocResult {
    // Resolve the prepared fixture root used for relative test paths.
    const cwd_path = try std.Io.Dir.cwd().realPathFileAlloc(io, ".", allocator);
    defer allocator.free(cwd_path);
    const roc_path = roc_binary_path;

    // Build argv: [roc_path, ...args]
    const argv = try std.mem.concat(allocator, []const u8, &.{
        &.{roc_path},
        args,
    });
    defer allocator.free(argv);

    var env = try buildIsolatedTestEnvMap(io, allocator, null);
    defer env.deinit(io, allocator);
    const result = try runChildWithTimeout(io, allocator, argv, .{
        .cwd = cwd_path,
        .env_map = &env.env_map,
        .max_output_bytes = 10 * 1024 * 1024,
        .stdin = stdin_input,
    });

    return RocResult{
        .stdout = result.stdout,
        .stderr = result.stderr,
        .term = result.term,
    };
}
