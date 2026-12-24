//! Shared harness helpers for in-process Roc fuzzers.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const compile = @import("compile");

const BuildEnv = compile.BuildEnv;
const CoreCtx = compile.CoreCtx;
const signal_handler = base.signal_handler;
const writeStderr = base.stack_overflow.writeStderr;

/// Install the compiler's fault handling on the fuzzing thread, as the CLI's
/// `main` and every compile worker thread do. A single-threaded `BuildEnv`
/// runs compile-time evaluation on the calling thread, and a Roc program's
/// own stack overflow there is caught by the evaluation's crash boundary only
/// through the installed guard-page handler; without it the overflow takes
/// the process down as a segmentation fault instead of becoming the
/// program's reported crash.
///
/// Every fault the handler does not recover from aborts, so AFL++ still sees
/// the process die on a signal: the CLI's callbacks exit with a status
/// instead, which AFL++ would not count as a crash.
///
/// Failing to install is an environment failure, not a finding: fuzzing
/// without the handler would report a Roc program's caught stack overflow as
/// a compiler crash, so the harness stops instead.
pub fn installCrashHandling() void {
    if (!signal_handler.installForCurrentThread(.{
        .stack_overflow = abortOnCompilerStackOverflow,
        .access_violation = abortOnAccessViolation,
        .arithmetic_error = abortOnArithmeticError,
    })) {
        @panic("fuzz harness could not install the compiler's fault handling on this thread");
    }
}

fn abortOnCompilerStackOverflow() noreturn {
    writeStderr("\nThe Roc compiler overflowed its stack memory.\n");
    std.process.abort();
}

fn abortOnAccessViolation(fault_addr: usize, context: signal_handler.AccessViolationContext) noreturn {
    var addr_buf: [18]u8 = undefined;
    writeStderr("\nSegmentation fault in the Roc compiler at address ");
    writeStderr(base.memory_fault.formatHex(fault_addr, &addr_buf));
    writeStderr("\n");
    if (comptime signal_handler.AccessViolationContext != void) {
        if (context) |cpu_context| {
            std.debug.dumpCurrentStackTrace(.{ .context = cpu_context, .allow_unsafe_unwind = true });
        }
    }
    std.process.abort();
}

fn abortOnArithmeticError() noreturn {
    writeStderr("\nThe Roc compiler divided by zero.\n");
    std.process.abort();
}

/// Keep a fuzz iteration off the network. `BuildEnv.init` wires real HTTP
/// downloads into its filesystem; a fuzzer that keeps them spends seconds per
/// generated URL package header on DNS and TLS, which AFL++ reports as hangs.
/// Without a fetcher, URL packages report a download failure like any other
/// unreachable package.
///
/// The package cache moves too, to `<tmp_root>/<pid>-packages` beside the
/// iteration's generated files, so an iteration neither stages downloads in
/// the user's real cache nor resolves a URL package from it: every URL
/// package is missing, whatever this machine has downloaded before.
pub fn isolatePackages(build_env: *BuildEnv, tmp_root: []const u8) void {
    build_env.filesystem.vtable.fetchUrl = &offlineFetchUrl;
    std.debug.assert(build_env.package_cache_dir == null);
    build_env.package_cache_dir = std.fmt.allocPrint(build_env.gpa, "{s}/{d}-packages", .{ tmp_root, currentProcessId() }) catch @panic("OOM setting the fuzz package cache");
}

fn offlineFetchUrl(_: ?*anyopaque, _: std.Io, _: std.mem.Allocator, _: []const u8, _: []const u8, _: ?u64) CoreCtx.FetchUrlError!u64 {
    return error.Unsupported;
}

pub const GeneratedFile = struct {
    name: []const u8,
    source: []const u8,
};

pub fn printGeneratedFiles(files: []const GeneratedFile) void {
    for (files) |file| {
        std.debug.print("Generated {s}:\n==========\n{s}\n==========\n\n", .{ file.name, file.source });
    }
}

pub fn writeGeneratedFiles(
    allocator: std.mem.Allocator,
    fuzz_io: std.Io,
    tmp_root: []const u8,
    files: []const GeneratedFile,
) anyerror![][:0]u8 {
    std.Io.Dir.createDirAbsolute(fuzz_io, tmp_root, .default_dir) catch |err| switch (err) {
        error.PathAlreadyExists => {},
        else => return err,
    };

    // Remove stale files from prior persistent-mode iterations or crashed runs
    // so earlier generated modules cannot bleed across iterations or skew AFL++
    // calibration stability.
    cleanGeneratedDirs(fuzz_io, tmp_root);

    var case_path_buf: [256]u8 = undefined;
    const case_path = try std.fmt.bufPrint(&case_path_buf, "{s}/{d}", .{ tmp_root, currentProcessId() });
    try std.Io.Dir.createDirAbsolute(fuzz_io, case_path, .default_dir);

    var tmp_dir = try std.Io.Dir.openDirAbsolute(fuzz_io, case_path, .{});
    defer tmp_dir.close(fuzz_io);

    const abs_paths = try allocator.alloc([:0]u8, files.len);
    errdefer allocator.free(abs_paths);
    var initialized: usize = 0;
    errdefer {
        for (abs_paths[0..initialized]) |path| allocator.free(path);
    }

    for (files, 0..) |file, index| {
        try tmp_dir.writeFile(fuzz_io, .{ .sub_path = file.name, .data = file.source });
        abs_paths[index] = try tmp_dir.realPathFileAlloc(fuzz_io, file.name, allocator);
        initialized += 1;
    }

    return abs_paths;
}

/// Remove the current process's generated source and isolated package cache
/// directories under `tmp_root`. Safe to call both before writing (to clear
/// leftovers from a crashed run) and via `defer` after `BuildEnv.deinit()`.
pub fn cleanGeneratedDirs(fuzz_io: std.Io, tmp_root: []const u8) void {
    const pid = currentProcessId();
    var case_path_buf: [256]u8 = undefined;
    if (std.fmt.bufPrint(&case_path_buf, "{s}/{d}", .{ tmp_root, pid })) |case_path| {
        std.Io.Dir.cwd().deleteTree(fuzz_io, case_path) catch {};
    } else |_| {}
    var pkg_path_buf: [256]u8 = undefined;
    if (std.fmt.bufPrint(&pkg_path_buf, "{s}/{d}-packages", .{ tmp_root, pid })) |pkg_path| {
        std.Io.Dir.cwd().deleteTree(fuzz_io, pkg_path) catch {};
    } else |_| {}
}

pub fn freeGeneratedPaths(allocator: std.mem.Allocator, abs_paths: [][:0]u8) void {
    for (abs_paths) |path| allocator.free(path);
    allocator.free(abs_paths);
}

pub fn assertNoBlockingReports(
    build_env: *BuildEnv,
    debug: bool,
    files: []const GeneratedFile,
    failure_context: []const u8,
) std.mem.Allocator.Error!void {
    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var blocking_report_title: ?[]const u8 = null;
    for (drained) |mod| {
        for (mod.reports) |report| {
            if (debug) {
                std.debug.print("{s}: {s} ({s})\n", .{ mod.abs_path, report.title, @tagName(report.severity) });
            }
            if (report.severity == .runtime_error or report.severity == .fatal) {
                blocking_report_title = report.title;
                break;
            }
        }
        if (blocking_report_title != null) break;
    }

    if (blocking_report_title) |title| {
        if (!debug) printGeneratedFiles(files);
        std.debug.panic("{s}: {s}", .{ failure_context, title });
    }
}

fn currentProcessId() u64 {
    return if (builtin.os.tag == .windows)
        std.os.windows.GetCurrentProcessId()
    else
        @intCast(std.c.getpid());
}
