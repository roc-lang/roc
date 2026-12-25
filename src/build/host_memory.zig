//! Host and process memory readings for the test runners and MiniCI.
//!
//! The test pools size their concurrency and enforce per-process budgets from
//! these readings, and MiniCI records them around each phase.

const std = @import("std");
const builtin = @import("builtin");
const posix = std.posix;

/// Bytes in a mebibyte.
pub const mib: u64 = 1024 * 1024;
/// Bytes in a gibibyte.
pub const gib: u64 = 1024 * mib;

/// How much memory the host has, and how much of it new work can use.
pub const Host = struct {
    total_bytes: u64,
    /// RAM new work can use without pushing anything else out to swap.
    available_bytes: u64,
    /// Free swap (on Windows, free pagefile-backed commit), where the host
    /// states it.
    free_swap_bytes: ?u64,
};

/// The host's memory right now, or null where the host states none.
pub fn host() ?Host {
    if (comptime builtin.os.tag == .linux) return linuxHost();
    if (comptime builtin.os.tag == .macos) return macosHost();
    if (comptime builtin.os.tag == .windows) return windowsHost();
    return null;
}

/// How many workers fit in `available_bytes` when each may use up to
/// `bytes_per_worker` and `reserve_bytes` stays free for everything else on
/// the host. Never more than `limit`, and never fewer than one.
pub fn workersThatFit(available_bytes: u64, reserve_bytes: u64, bytes_per_worker: u64, limit: usize) usize {
    const fits = (available_bytes -| reserve_bytes) / bytes_per_worker;
    return @intCast(@max(1, @min(fits, @as(u64, limit))));
}

/// The bytes a `rusage.maxrss` states. For a process reaped with `wait4`, that
/// is the peak of the largest single process among it and the descendants it
/// reaped.
pub fn peakResidentBytes(maxrss: isize) u64 {
    const max_rss: u64 = @intCast(@max(0, maxrss));
    // Darwin counts bytes; every other host counts KiB.
    return if (comptime builtin.os.tag.isDarwin()) max_rss else max_rss * 1024;
}

/// One process and how much memory it holds resident.
pub const Process = struct {
    pid: posix.pid_t,
    resident_bytes: u64,
};

/// The process among `pid` and its descendants that holds the most memory
/// right now, or null when `pid` cannot be read. Descendants are followed on
/// Linux only.
pub fn largestInTree(pid: posix.pid_t) ?Process {
    if (comptime builtin.os.tag == .linux) return linuxLargestInTree(pid, 0);
    if (comptime builtin.os.tag == .macos) {
        return .{ .pid = pid, .resident_bytes = macosResidentBytes(pid) orelse return null };
    }
    return null;
}

/// The most memory the Windows process behind this handle has held resident,
/// or null when it cannot be read. The handle still states it after the
/// process exits.
pub fn windowsPeakResidentBytes(process: std.process.Child.Id) ?u64 {
    if (comptime builtin.os.tag != .windows) return null;
    var counters: ProcessMemoryCounters = undefined;
    counters.cb = @sizeOf(ProcessMemoryCounters);
    if (K32GetProcessMemoryInfo(process, &counters, counters.cb) == 0) return null;
    return counters.PeakWorkingSetSize;
}

/// Makes this process and everything it forks the kernel's first choice to
/// kill when the host runs out of memory, ahead of the program supervising it.
pub fn volunteerForOomKill() void {
    if (comptime builtin.os.tag != .linux) return;
    const linux = std.os.linux;
    const open_rc = linux.openat(linux.AT.FDCWD, "/proc/self/oom_score_adj", .{ .ACCMODE = .WRONLY, .CLOEXEC = true }, 0);
    if (linux.errno(open_rc) != .SUCCESS) return;
    const fd: i32 = @intCast(open_rc);
    defer _ = linux.close(fd);
    const highest = "1000";
    _ = linux.write(fd, highest, highest.len);
}

// Linux

/// Reads a small procfs file with bare system calls, so it is safe in any
/// thread and allocates nothing. Null when it cannot be read.
fn readProcFile(path: [*:0]const u8, buf: []u8) ?[]const u8 {
    const linux = std.os.linux;
    const open_rc = linux.openat(linux.AT.FDCWD, path, .{ .CLOEXEC = true }, 0);
    if (linux.errno(open_rc) != .SUCCESS) return null;
    const fd: i32 = @intCast(open_rc);
    defer _ = linux.close(fd);
    var len: usize = 0;
    while (len < buf.len) {
        const read_rc = linux.read(fd, buf[len..].ptr, buf.len - len);
        const errno = linux.errno(read_rc);
        if (errno == .INTR) continue;
        if (errno != .SUCCESS) return null;
        if (read_rc == 0) break;
        len += read_rc;
    }
    return buf[0..len];
}

/// The bytes a `Name:   123 kB` line of `/proc/meminfo` states.
fn meminfoBytes(meminfo: []const u8, name: []const u8) ?u64 {
    var lines = std.mem.splitScalar(u8, meminfo, '\n');
    while (lines.next()) |line| {
        if (!std.mem.startsWith(u8, line, name)) continue;
        if (line.len == name.len or line[name.len] != ':') continue;
        var fields = std.mem.tokenizeAny(u8, line[name.len + 1 ..], " \t");
        const kib = std.fmt.parseInt(u64, fields.next() orelse return null, 10) catch return null;
        if (!std.mem.eql(u8, fields.next() orelse return null, "kB")) return null;
        return std.math.mul(u64, kib, 1024) catch null;
    }
    return null;
}

fn parseMeminfo(meminfo: []const u8) ?Host {
    return .{
        .total_bytes = meminfoBytes(meminfo, "MemTotal") orelse return null,
        .available_bytes = meminfoBytes(meminfo, "MemAvailable") orelse return null,
        .free_swap_bytes = meminfoBytes(meminfo, "SwapFree"),
    };
}

fn linuxHost() ?Host {
    var buf: [16 * 1024]u8 = undefined;
    return parseMeminfo(readProcFile("/proc/meminfo", &buf) orelse return null);
}

/// The resident pages a `/proc/<pid>/statm` line states.
fn statmResidentPages(statm: []const u8) ?u64 {
    var fields = std.mem.tokenizeAny(u8, statm, " \n");
    _ = fields.next() orelse return null;
    return std.fmt.parseInt(u64, fields.next() orelse return null, 10) catch null;
}

/// Test children nest a few processes deep. The bound only stops a walk over
/// a process tree that is being created faster than it is read.
const max_tree_depth = 16;

fn linuxLargestInTree(pid: posix.pid_t, depth: usize) ?Process {
    if (comptime builtin.os.tag != .linux) return null;
    var path_buf: [64]u8 = undefined;
    var buf: [4096]u8 = undefined;

    const statm_path = std.mem.printSentinel(&path_buf, "/proc/{d}/statm", .{pid}, 0) catch return null;
    const pages = statmResidentPages(readProcFile(statm_path.ptr, &buf) orelse return null) orelse return null;
    var largest: Process = .{ .pid = pid, .resident_bytes = pages * std.heap.pageSize() };
    if (depth == max_tree_depth) return largest;

    // Each thread lists the children it forked, so every thread is read.
    const linux = std.os.linux;
    const task_path = std.mem.printSentinel(&path_buf, "/proc/{d}/task", .{pid}, 0) catch return largest;
    const open_rc = linux.openat(linux.AT.FDCWD, task_path.ptr, .{ .DIRECTORY = true, .CLOEXEC = true }, 0);
    if (linux.errno(open_rc) != .SUCCESS) return largest;
    const task_fd: i32 = @intCast(open_rc);
    defer _ = linux.close(task_fd);

    var entries: [2048]u8 align(@alignOf(linux.dirent64)) = undefined;
    while (true) {
        const read_rc = linux.getdents64(task_fd, &entries, entries.len);
        if (linux.errno(read_rc) != .SUCCESS or read_rc == 0) return largest;
        var offset: usize = 0;
        while (offset < read_rc) {
            const entry: *align(1) const linux.dirent64 = @ptrCast(&entries[offset]);
            const name = std.mem.sliceTo(@as([*:0]const u8, @ptrCast(&entries[offset + @offsetOf(linux.dirent64, "name")])), 0);
            offset += entry.reclen;
            const tid = std.fmt.parseInt(posix.pid_t, name, 10) catch continue;

            const children_path = std.mem.printSentinel(&path_buf, "/proc/{d}/task/{d}/children", .{ pid, tid }, 0) catch continue;
            const children = readProcFile(children_path.ptr, &buf) orelse continue;
            var child_pids = std.mem.tokenizeAny(u8, children, " \n");
            while (child_pids.next()) |text| {
                const child = std.fmt.parseInt(posix.pid_t, text, 10) catch continue;
                const below = linuxLargestInTree(child, depth + 1) orelse continue;
                if (below.resident_bytes > largest.resident_bytes) largest = below;
            }
        }
    }
}

// macOS

fn macosHost() ?Host {
    if (comptime builtin.os.tag != .macos) return null;
    const total = sysctlValue(u64, "hw.memsize") orelse return null;
    // The percentage of RAM the kernel counts as free when it decides whether
    // the host is under memory pressure.
    const free_percent = sysctlValue(c_int, "kern.memorystatus_level") orelse return null;
    return .{
        .total_bytes = total,
        .available_bytes = total / 100 * @as(u64, @intCast(std.math.clamp(free_percent, 0, 100))),
        .free_swap_bytes = null,
    };
}

fn sysctlValue(comptime T: type, name: [*:0]const u8) ?T {
    var value: T = undefined;
    var len: usize = @sizeOf(T);
    if (std.c.sysctlbyname(name, &value, &len, null, 0) != 0 or len != @sizeOf(T)) return null;
    return value;
}

fn macosResidentBytes(pid: posix.pid_t) ?u64 {
    if (comptime builtin.os.tag != .macos) return null;
    var info: ProcTaskInfo = undefined;
    if (proc_pidinfo(pid, proc_pid_task_info, 0, &info, @sizeOf(ProcTaskInfo)) != @sizeOf(ProcTaskInfo)) return null;
    return info.pti_resident_size;
}

const proc_pid_task_info: c_int = 4;

/// `struct proc_taskinfo` from XNU's proc_info.h; the layout is kernel ABI.
const ProcTaskInfo = extern struct {
    pti_virtual_size: u64,
    pti_resident_size: u64,
    pti_times: [4]u64,
    pti_counts: [12]i32,
};

extern "c" fn proc_pidinfo(pid: posix.pid_t, flavor: c_int, arg: u64, buffer: *anyopaque, size: c_int) c_int;

// Windows

fn windowsHost() ?Host {
    if (comptime builtin.os.tag != .windows) return null;
    var status: MemoryStatusEx = undefined;
    status.dwLength = @sizeOf(MemoryStatusEx);
    if (GlobalMemoryStatusEx(&status) == 0) return null;
    return .{
        .total_bytes = status.ullTotalPhys,
        .available_bytes = status.ullAvailPhys,
        .free_swap_bytes = status.ullAvailPageFile,
    };
}

const MemoryStatusEx = extern struct {
    dwLength: u32,
    dwMemoryLoad: u32,
    ullTotalPhys: u64,
    ullAvailPhys: u64,
    ullTotalPageFile: u64,
    ullAvailPageFile: u64,
    ullTotalVirtual: u64,
    ullAvailVirtual: u64,
    ullAvailExtendedVirtual: u64,
};

extern "kernel32" fn GlobalMemoryStatusEx(status: *MemoryStatusEx) callconv(.winapi) i32;

const ProcessMemoryCounters = extern struct {
    cb: u32,
    PageFaultCount: u32,
    PeakWorkingSetSize: usize,
    WorkingSetSize: usize,
    QuotaPeakPagedPoolUsage: usize,
    QuotaPagedPoolUsage: usize,
    QuotaPeakNonPagedPoolUsage: usize,
    QuotaNonPagedPoolUsage: usize,
    PagefileUsage: usize,
    PeakPagefileUsage: usize,
};

extern "kernel32" fn K32GetProcessMemoryInfo(process: std.process.Child.Id, counters: *ProcessMemoryCounters, size: u32) callconv(.winapi) i32;

test "parseMeminfo reads the total, available, and free swap sizes" {
    const parsed = parseMeminfo(
        \\MemTotal:       32650980 kB
        \\MemFree:          123456 kB
        \\MemAvailable:  16384000 kB
        \\SwapTotal:       8388608 kB
        \\SwapFree:        4194304 kB
        \\
    ) orelse return error.Unparsed;
    try std.testing.expectEqual(@as(u64, 32650980 * 1024), parsed.total_bytes);
    try std.testing.expectEqual(@as(u64, 16384000 * 1024), parsed.available_bytes);
    try std.testing.expectEqual(@as(?u64, 4194304 * 1024), parsed.free_swap_bytes);

    try std.testing.expectEqual(null, parseMeminfo("MemTotal: 5 kB\n"));
    try std.testing.expectEqual(null, parseMeminfo("MemTotal: 5 kB\nMemAvailable: unknown kB\n"));
    try std.testing.expectEqual(null, parseMeminfo("MemTotal: 5 kB\nMemAvailable: 5 MB\n"));
}

test "workersThatFit leaves the reserve free and always runs one worker" {
    // Four CPUs of a 16 GiB host with 2 GiB reserved.
    try std.testing.expectEqual(4, workersThatFit(15 * gib, 2 * gib, 1 * gib, 4));
    try std.testing.expectEqual(2, workersThatFit(15 * gib, 2 * gib, 6 * gib, 4));
    try std.testing.expectEqual(1, workersThatFit(15 * gib, 2 * gib, 20 * gib, 4));
    try std.testing.expectEqual(1, workersThatFit(1 * gib, 2 * gib, 1 * gib, 4));
}

test "the host states its memory on every host CI runs" {
    if (builtin.os.tag != .linux and builtin.os.tag != .macos and builtin.os.tag != .windows) return error.SkipZigTest;
    const memory = host() orelse return error.NoHostMemory;
    try std.testing.expect(memory.total_bytes >= memory.available_bytes);
    try std.testing.expect(memory.available_bytes > 0);
}

test "a process tree's largest resident size covers this process" {
    if (builtin.os.tag != .linux and builtin.os.tag != .macos) return error.SkipZigTest;
    const held = try std.testing.allocator.alloc(u8, 64 * mib);
    defer std.testing.allocator.free(held);
    @memset(held, 1);
    const pid = if (comptime builtin.os.tag == .linux) std.os.linux.getpid() else std.c.getpid();
    const largest = largestInTree(pid) orelse return error.Unreadable;
    try std.testing.expect(largest.resident_bytes >= held.len);
}
