//! A minimal std.Io implementation for shim and platform-host code, and the
//! shared `page_size_max`.
//!
//! The shims only need std.Io for std.Io.Mutex and for reading the small
//! shared-memory coordination file. The test platform hosts also use
//! std.debug.print plus simple stdin/stdout/stderr effects. Using
//! std.Io.Threaded in those static archives pulls the full threaded vtable into
//! user program links, including filesystem/stat/timestamp code that user
//! programs should not have to link.
//!
//! It also holds `page_size_max`, which every root built for the target sets.
//! It imports only std and builtin, so any root can import it.

const std = @import("std");
const builtin = @import("builtin");

/// Returns a minimal std.Io implementation for shim and platform-host code.
pub fn io() std.Io {
    return switch (comptime builtin.os.tag) {
        .linux => .{ .userdata = null, .vtable = &Shim(linux_os).vtable },
        .windows => .{ .userdata = null, .vtable = &Shim(windows_os).vtable },
        .driverkit, .ios, .maccatalyst, .macos, .tvos, .visionos, .watchos => .{
            .userdata = null,
            .vtable = &Shim(macos_os).vtable,
        },
        // Any other host (FreeBSD/NetBSD/OpenBSD/Solaris/etc.) falls through to
        // std.Io.failing, whose vtable panics on every method call. This is a
        // trap rather than working IO—those targets aren't supported by the
        // shim yet and need their own vtable added above.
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
        .freebsd,
        .openbsd,
        .netbsd,
        .uefi,
        .@"3ds",
        .ps3,
        .ps4,
        .ps5,
        .psp,
        .vita,
        .emscripten,
        .wasi,
        .amdhsa,
        .amdpal,
        .cuda,
        .mesa3d,
        .nvcl,
        .opencl,
        .opengl,
        .vulkan,
        => std.Io.failing,
    };
}

/// Returns no ELF debug info search paths, avoiding filesystem access in user programs.
pub fn elfDebugInfoSearchPaths(_: []const u8) if (builtin.object_format == .elf) std.debug.ElfFile.DebugInfoSearchPaths else void {
    if (comptime builtin.object_format == .elf) return std.debug.ElfFile.DebugInfoSearchPaths.none;
    return;
}

/// `std.Options.page_size_max` for every root built for the target: 64 KiB on
/// 32-bit Arm Linux, Zig's default elsewhere.
///
/// Zig fixes 32-bit Arm Linux pages at 4 KiB, so `std.heap.pageSize()` never
/// asks the kernel. An arm64 kernel with 16 KiB or 64 KiB pages also runs
/// 32-bit Arm programs, and rejects a munmap that starts on a 4 KiB boundary;
/// `std.posix.munmap` treats that as unreachable. 64 KiB is the largest arm64
/// page, so with it as the maximum `pageSize()` asks the kernel, as on arm64.
pub const page_size_max: ?usize = if (builtin.os.tag == .linux and builtin.cpu.arch.isArm()) 64 << 10 else null;

/// Shared `std.Options` value for the shims, the builtins static libraries and
/// the platform hosts—every static archive roc links into a program it
/// produces. Its first two settings keep std from reaching for a symbol that
/// link cannot resolve; the third is `page_size_max`, which every root built
/// for the target sets.
///
/// Zig 0.16's `std.debug.SelfInfo` on Windows references
/// `ntdll.LdrRegisterDllNotification`, which isn't linked into roc-compiled
/// programs that embed these static archives—leaving stack tracing on would
/// trigger an unresolved-symbol link error.
///
/// `std.heap.defaultQueryPageSize` reaches the auxiliary vector through
/// `getauxval`; with no libc that is an extern call whose weak definition Zig
/// emits only for executables, so a static archive is left referencing it and
/// the `-nostdlib` link of a roc program has nothing to bind it to. Only
/// targets whose page size is not comptime-known query it at all, which is why
/// aarch64 Linux and 32-bit Arm Linux (see `page_size_max`) hit this and
/// x86-64 does not. See `queryPageSize`.
///
/// Hosts that need extra fields (e.g. `logFn`, `log_level`) should declare
/// their own `std.Options` literal rather than alias this one, and set both
/// `page_size_max` and `queryPageSize` in it from this file.
pub const std_options_static_archive: std.Options = .{
    .allow_stack_tracing = false,
    .queryPageSize = queryPageSize,
    .page_size_max = page_size_max,
};

/// Page size for code linked into roc-produced programs.
///
/// libc reads the auxiliary vector during its own startup, so where it is
/// linked std's own query answers exactly. Without it these archives have no
/// auxiliary vector to read—they are not the program's entry point, so nothing
/// populates `std.os.linux.elf_aux_maybe`—so report the target's largest
/// supported page size. Allocations rounded up to it stay page-aligned for
/// whatever smaller page size the kernel actually uses, which is also what std
/// itself settles on when the auxiliary vector is unavailable. On 32-bit Arm
/// this rounds every `page_allocator` allocation in these archives up to
/// 64 KiB of address space (not RAM), as on arm64.
pub fn queryPageSize() usize {
    if (comptime builtin.link_libc) return std.heap.defaultQueryPageSize();
    return std.heap.page_size_max;
}

/// Builds the shim's std.Io vtable around one host's primitive operations.
/// `Os` supplies the futex, executable-path, and open-file vtable entries
/// directly, plus `read`/`write`/`pread`/`close` on a single handle and the
/// `lockStderr`/`tryLockStderr`/`unlockStderr` hooks guarding the shared
/// stderr writer.
fn Shim(comptime Os: type) type {
    return struct {
        var stderr_writer: std.Io.File.Writer = undefined;
        var stderr_writer_initialized = false;

        const vtable: std.Io.VTable = blk: {
            var result = std.Io.failing.vtable.*;
            result.futexWait = futexWait;
            result.futexWaitUncancelable = Os.futexWaitUncancelable;
            result.futexWake = Os.futexWake;
            result.operate = operate;
            result.processExecutablePath = Os.processExecutablePath;
            result.lockStderr = lockStderr;
            result.tryLockStderr = tryLockStderr;
            result.unlockStderr = unlockStderr;
            result.swapCancelProtection = swapCancelProtection;
            result.dirOpenFile = Os.dirOpenFile;
            result.fileReadPositional = fileReadPositional;
            result.fileClose = fileClose;
            break :blk result;
        };

        fn futexWait(_: ?*anyopaque, ptr: *const u32, expected: u32, _: std.Io.Timeout) std.Io.Cancelable!void {
            Os.futexWaitUncancelable(null, ptr, expected);
        }

        fn operate(_: ?*anyopaque, operation: std.Io.Operation) std.Io.Cancelable!std.Io.Operation.Result {
            return switch (operation) {
                .file_read_streaming => |op| .{ .file_read_streaming = fileReadStreaming(op.file, op.data) },
                .file_write_streaming => |op| .{ .file_write_streaming = fileWriteStreaming(op.file, op.header, op.data, op.splat) },
                .device_io_control => @panic("device_io_control unsupported in shim"),
                .net_receive => .{ .net_receive = .{ error.NetworkDown, 0 } },
                .net_send => .{ .net_send = .{ error.NetworkDown, 0 } },
                .net_read => .{ .net_read = error.NetworkDown },
                .net_write => .{ .net_write = error.NetworkDown },
            };
        }

        fn initStderrWriter() void {
            if (stderr_writer_initialized) return;
            stderr_writer = std.Io.File.stderr().writerStreaming(io(), &.{});
            stderr_writer_initialized = true;
        }

        fn lockStderr(_: ?*anyopaque, terminal_mode: ?std.Io.Terminal.Mode) std.Io.Cancelable!std.Io.LockedStderr {
            initStderrWriter();
            Os.lockStderr();
            return .{
                .file_writer = &stderr_writer,
                .terminal_mode = terminal_mode orelse .no_color,
            };
        }

        fn tryLockStderr(_: ?*anyopaque, _: ?std.Io.Terminal.Mode) std.Io.Cancelable!?std.Io.LockedStderr {
            initStderrWriter();
            if (!Os.tryLockStderr()) return null;
            return .{
                .file_writer = &stderr_writer,
                .terminal_mode = .no_color,
            };
        }

        fn unlockStderr(_: ?*anyopaque) void {
            if (stderr_writer.err == null) stderr_writer.interface.flush() catch {};
            stderr_writer.err = null;
            stderr_writer.interface.end = 0;
            stderr_writer.interface.buffer = &.{};
            Os.unlockStderr();
        }

        fn swapCancelProtection(_: ?*anyopaque, _: std.Io.CancelProtection) std.Io.CancelProtection {
            return .unblocked;
        }

        fn fileReadPositional(
            _: ?*anyopaque,
            file: std.Io.File,
            data: []const []u8,
            offset: u64,
        ) std.Io.File.ReadPositionalError!usize {
            var total: usize = 0;
            for (data) |buffer| {
                if (buffer.len == 0) continue;
                const n = try Os.pread(file.handle, buffer, offset + total);
                total += n;
                if (n < buffer.len) break;
            }
            return total;
        }

        fn fileReadStreaming(
            file: std.Io.File,
            data: []const []u8,
        ) std.Io.Operation.FileReadStreaming.Result {
            for (data) |buffer| {
                if (buffer.len == 0) continue;
                return Os.read(file.handle, buffer);
            }
            return 0;
        }

        fn fileWriteStreaming(
            file: std.Io.File,
            header: []const u8,
            data: []const []const u8,
            splat: usize,
        ) std.Io.Operation.FileWriteStreaming.Result {
            var total: usize = 0;
            if (header.len > 0) {
                const n = try Os.write(file.handle, header);
                total += n;
                if (n < header.len) return total;
            }
            for (data, 0..) |buffer, index| {
                const repeat_count = if (index == data.len - 1) splat else 1;
                for (0..repeat_count) |_| {
                    if (buffer.len == 0) continue;
                    const n = try Os.write(file.handle, buffer);
                    total += n;
                    if (n < buffer.len) return total;
                }
            }
            return total;
        }

        fn fileClose(_: ?*anyopaque, files: []const std.Io.File) void {
            for (files) |file| Os.close(file.handle);
        }
    };
}

/// Maps a failed POSIX `openat` errno (Linux or libc) to `std.Io.File.OpenError`.
fn posixOpenError(errno: anytype) std.Io.File.OpenError {
    if (errno == .ACCES) return error.AccessDenied;
    if (errno == .AGAIN) return error.WouldBlock;
    if (errno == .BUSY) return error.DeviceBusy;
    if (errno == .EXIST) return error.PathAlreadyExists;
    if (errno == .FBIG or errno == .OVERFLOW) return error.FileTooBig;
    if (errno == .INVAL) return error.BadPathName;
    if (errno == .ISDIR) return error.IsDir;
    if (errno == .LOOP) return error.SymLinkLoop;
    if (errno == .MFILE) return error.ProcessFdQuotaExceeded;
    if (errno == .NAMETOOLONG) return error.NameTooLong;
    if (errno == .NFILE) return error.SystemFdQuotaExceeded;
    if (errno == .NODEV or errno == .NXIO) return error.NoDevice;
    if (errno == .NOENT or errno == .SRCH) return error.FileNotFound;
    if (errno == .NOMEM) return error.SystemResources;
    if (errno == .NOSPC) return error.NoSpaceLeft;
    if (errno == .NOTDIR) return error.NotDir;
    if (errno == .PERM) return error.PermissionDenied;
    if (errno == .ROFS) return error.ReadOnlyFileSystem;
    if (errno == .TXTBSY) return error.FileBusy;
    return error.Unexpected;
}

/// Maps a failed POSIX `read` errno other than `INTR` to its streaming-read error.
fn posixReadError(errno: anytype) std.Io.Operation.FileReadStreaming.Error {
    if (errno == .AGAIN) return error.WouldBlock;
    if (errno == .BADF) return error.NotOpenForReading;
    if (errno == .IO) return error.InputOutput;
    if (errno == .ISDIR) return error.IsDir;
    if (errno == .NOBUFS or errno == .NOMEM) return error.SystemResources;
    if (errno == .NOTCONN) return error.SocketUnconnected;
    if (errno == .CONNRESET) return error.ConnectionResetByPeer;
    return error.Unexpected;
}

/// Maps a failed POSIX `pread` errno other than `INTR` to its positional-read error.
fn posixPreadError(errno: anytype) std.Io.File.ReadPositionalError {
    if (errno == .AGAIN) return error.WouldBlock;
    if (errno == .BADF) return error.NotOpenForReading;
    if (errno == .IO) return error.InputOutput;
    if (errno == .ISDIR) return error.IsDir;
    if (errno == .NOBUFS or errno == .NOMEM) return error.SystemResources;
    if (errno == .NXIO or errno == .SPIPE or errno == .OVERFLOW) return error.Unseekable;
    return error.Unexpected;
}

/// Linux primitives for `Shim`, issued as raw syscalls.
const linux_os = struct {
    fn futexWaitUncancelable(_: ?*anyopaque, ptr: *const u32, expected: u32) void {
        if (builtin.single_threaded) unreachable; // a single-threaded build has no other thread that could wake this waiter

        const linux = std.os.linux;
        const errno = linux.errno(linux.futex_4arg(
            ptr,
            .{ .cmd = .WAIT, .private = true },
            expected,
            null,
        ));
        if (errno == .SUCCESS or errno == .INTR or errno == .AGAIN or errno == .INVAL or errno == .TIMEDOUT) return;
        unreachable; // FUTEX_WAIT on a valid private word reports only the errnos accepted above
    }

    fn futexWake(_: ?*anyopaque, ptr: *const u32, max_waiters: u32) void {
        if (max_waiters == 0 or builtin.single_threaded) return;

        const linux = std.os.linux;
        const errno = linux.errno(linux.futex_3arg(
            ptr,
            .{ .cmd = .WAKE, .private = true },
            @min(max_waiters, std.math.maxInt(i32)),
        ));
        if (errno == .SUCCESS or errno == .INVAL or errno == .FAULT) return;
        unreachable; // FUTEX_WAKE on a private word reports only the errnos accepted above
    }

    fn lockStderr() void {}

    fn tryLockStderr() bool {
        return true;
    }

    fn unlockStderr() void {}

    fn processExecutablePath(_: ?*anyopaque, out_buffer: []u8) std.process.ExecutablePathError!usize {
        const linux = std.os.linux;
        const rc = linux.readlink("/proc/self/exe", out_buffer.ptr, out_buffer.len);
        const errno = linux.errno(rc);
        if (errno == .SUCCESS) return if (rc == out_buffer.len) error.NameTooLong else rc;
        if (errno == .ACCES) return error.AccessDenied;
        if (errno == .LOOP) return error.SymLinkLoop;
        if (errno == .NAMETOOLONG) return error.NameTooLong;
        if (errno == .NOENT) return error.FileNotFound;
        if (errno == .NOMEM) return error.SystemResources;
        if (errno == .NOTDIR) return error.NotDir;
        return error.Unexpected;
    }

    fn dirOpenFile(
        _: ?*anyopaque,
        dir: std.Io.Dir,
        sub_path: []const u8,
        options: std.Io.Dir.OpenFileOptions,
    ) std.Io.File.OpenError!std.Io.File {
        const linux = std.os.linux;

        if (std.mem.findScalar(u8, sub_path, 0) != null) return error.BadPathName;
        const sub_path_posix = std.posix.toPosixPath(sub_path) catch return error.NameTooLong;

        var flags: linux.O = .{
            .ACCMODE = switch (options.mode) {
                .read_only => .RDONLY,
                .write_only => .WRONLY,
                .read_write => .RDWR,
            },
        };
        if (@hasField(linux.O, "CLOEXEC")) flags.CLOEXEC = true;
        if (@hasField(linux.O, "NOCTTY")) flags.NOCTTY = !options.allow_ctty;
        if (@hasField(linux.O, "NOFOLLOW")) flags.NOFOLLOW = !options.follow_symlinks;
        if (@hasField(linux.O, "PATH")) flags.PATH = options.path_only;

        const rc = linux.openat(dir.handle, &sub_path_posix, flags, 0);
        const errno = linux.errno(rc);
        if (errno == .SUCCESS) {
            return .{
                .handle = @intCast(rc),
                .flags = .{ .nonblocking = false },
            };
        }
        return posixOpenError(errno);
    }

    fn read(fd: std.posix.fd_t, buffer: []u8) std.Io.Operation.FileReadStreaming.Result {
        const linux = std.os.linux;

        while (true) {
            const rc = linux.read(fd, buffer.ptr, buffer.len);
            const errno = linux.errno(rc);
            if (errno == .SUCCESS) return if (rc == 0) error.EndOfStream else rc;
            if (errno == .INTR) continue;
            return posixReadError(errno);
        }
    }

    fn write(fd: std.posix.fd_t, buffer: []const u8) std.Io.Operation.FileWriteStreaming.Result {
        const linux = std.os.linux;

        while (true) {
            const rc = linux.write(fd, buffer.ptr, buffer.len);
            const errno = linux.errno(rc);
            if (errno == .SUCCESS) return rc;
            if (errno == .INTR) continue;
            if (errno == .AGAIN) return error.WouldBlock;
            if (errno == .BADF) return error.NotOpenForWriting;
            if (errno == .BUSY) return error.DeviceBusy;
            if (errno == .DQUOT) return error.DiskQuota;
            if (errno == .FBIG) return error.FileTooBig;
            if (errno == .IO) return error.InputOutput;
            if (errno == .NODEV or errno == .NXIO) return error.NoDevice;
            if (errno == .NOSPC) return error.NoSpaceLeft;
            if (errno == .PERM) return error.PermissionDenied;
            if (errno == .PIPE) return error.BrokenPipe;
            if (errno == .TXTBSY) return error.FileBusy;
            return error.Unexpected;
        }
    }

    fn pread(fd: std.posix.fd_t, buffer: []u8, offset: u64) std.Io.File.ReadPositionalError!usize {
        const linux = std.os.linux;
        const signed_offset = std.math.cast(i64, offset) orelse return error.Unseekable;

        while (true) {
            const rc = linux.pread(fd, buffer.ptr, buffer.len, signed_offset);
            const errno = linux.errno(rc);
            if (errno == .SUCCESS) return rc;
            if (errno == .INTR) continue;
            return posixPreadError(errno);
        }
    }

    fn close(fd: std.posix.fd_t) void {
        _ = std.os.linux.close(fd);
    }
};

const win = struct {
    const BOOL = std.os.windows.BOOL;
    const DWORD = std.os.windows.DWORD;
    const HANDLE = std.os.windows.HANDLE;
    const SRWLOCK = std.os.windows.SRWLOCK;
    const SECURITY_ATTRIBUTES = std.os.windows.SECURITY_ATTRIBUTES;

    const OVERLAPPED = extern struct {
        Internal: usize,
        InternalHigh: usize,
        DUMMY: extern union {
            Pointer: ?*anyopaque,
            Offset: extern struct { Low: DWORD, High: DWORD },
        },
        hEvent: ?HANDLE,
    };

    // CreateFileW dwDesiredAccess
    const GENERIC_READ: DWORD = 0x80000000;
    const GENERIC_WRITE: DWORD = 0x40000000;

    // CreateFileW dwShareMode
    const FILE_SHARE_READ: DWORD = 0x00000001;
    const FILE_SHARE_WRITE: DWORD = 0x00000002;
    const FILE_SHARE_DELETE: DWORD = 0x00000004;

    // CreateFileW dwCreationDisposition
    const OPEN_EXISTING: DWORD = 3;

    // CreateFileW dwFlagsAndAttributes
    const FILE_ATTRIBUTE_NORMAL: DWORD = 0x00000080;
    const FILE_FLAG_BACKUP_SEMANTICS: DWORD = 0x02000000;

    // Returned on failure.
    const INVALID_HANDLE_VALUE: HANDLE = @ptrFromInt(std.math.maxInt(usize));

    extern "kernel32" fn WriteFile(
        hFile: HANDLE,
        lpBuffer: [*]const u8,
        nNumberOfBytesToWrite: DWORD,
        lpNumberOfBytesWritten: ?*DWORD,
        lpOverlapped: ?*OVERLAPPED,
    ) callconv(.winapi) BOOL;

    extern "kernel32" fn ReadFile(
        hFile: HANDLE,
        lpBuffer: [*]u8,
        nNumberOfBytesToRead: DWORD,
        lpNumberOfBytesRead: ?*DWORD,
        lpOverlapped: ?*OVERLAPPED,
    ) callconv(.winapi) BOOL;

    extern "kernel32" fn CloseHandle(hObject: HANDLE) callconv(.winapi) BOOL;

    extern "kernel32" fn GetModuleFileNameW(
        hModule: ?*anyopaque,
        lpFilename: [*]u16,
        nSize: DWORD,
    ) callconv(.winapi) DWORD;

    extern "kernel32" fn CreateFileW(
        lpFileName: [*:0]const u16,
        dwDesiredAccess: DWORD,
        dwShareMode: DWORD,
        lpSecurityAttributes: ?*SECURITY_ATTRIBUTES,
        dwCreationDisposition: DWORD,
        dwFlagsAndAttributes: DWORD,
        hTemplateFile: ?HANDLE,
    ) callconv(.winapi) HANDLE;
};

var windows_stderr_lock: win.SRWLOCK = .{};

/// Windows primitives for `Shim`, issued through Win32 and ntdll.
const windows_os = struct {
    // RtlWaitOnAddress is the Windows futex analogue (available since Win8).
    fn futexWaitUncancelable(_: ?*anyopaque, ptr: *const u32, expected: u32) void {
        if (builtin.single_threaded) unreachable; // a single-threaded build has no other thread that could wake this waiter
        var compare = expected;
        _ = std.os.windows.ntdll.RtlWaitOnAddress(
            @ptrCast(ptr),
            @ptrCast(&compare),
            @sizeOf(u32),
            null,
        );
    }

    fn futexWake(_: ?*anyopaque, ptr: *const u32, max_waiters: u32) void {
        if (max_waiters == 0 or builtin.single_threaded) return;
        if (max_waiters == 1) {
            std.os.windows.ntdll.RtlWakeAddressSingle(@ptrCast(ptr));
        } else {
            std.os.windows.ntdll.RtlWakeAddressAll(@ptrCast(ptr));
        }
    }

    fn lockStderr() void {
        std.os.windows.ntdll.RtlAcquireSRWLockExclusive(&windows_stderr_lock);
    }

    fn tryLockStderr() bool {
        return std.os.windows.ntdll.RtlTryAcquireSRWLockExclusive(&windows_stderr_lock) != .FALSE;
    }

    fn unlockStderr() void {
        std.os.windows.ntdll.RtlReleaseSRWLockExclusive(&windows_stderr_lock);
    }

    fn processExecutablePath(_: ?*anyopaque, out_buffer: []u8) std.process.ExecutablePathError!usize {
        var wbuf: [std.os.windows.PATH_MAX_WIDE]u16 = undefined;
        const n = win.GetModuleFileNameW(null, &wbuf, wbuf.len);
        if (n == 0) return error.Unexpected;
        if (n == wbuf.len) {
            // Buffer too small per Win32 docs; also signaled via GetLastError == ERROR_INSUFFICIENT_BUFFER.
            return error.NameTooLong;
        }
        const wide_slice = wbuf[0..n];
        const required = std.unicode.calcWtf8Len(wide_slice);
        if (required > out_buffer.len) return error.NameTooLong;
        return std.unicode.wtf16LeToWtf8(out_buffer, wide_slice);
    }

    fn dirOpenFile(
        _: ?*anyopaque,
        _: std.Io.Dir,
        sub_path: []const u8,
        options: std.Io.Dir.OpenFileOptions,
    ) std.Io.File.OpenError!std.Io.File {
        // sub_path is WTF-8 on Windows; convert to a NUL-terminated WTF-16 path.
        // We use the simple Win32 CreateFileW path (rather than NtCreateFile) to
        // keep the shim small. Relative paths are resolved against the process cwd
        // rather than `dir.handle`; this is sufficient for the small coordination
        // file the shim needs, which is always specified by absolute path.
        var path_w_buf: [std.os.windows.PATH_MAX_WIDE + 1]u16 = undefined;
        const path_w_len = std.unicode.wtf8ToWtf16Le(&path_w_buf, sub_path) catch return error.BadPathName;
        if (path_w_len >= path_w_buf.len) return error.NameTooLong;
        path_w_buf[path_w_len] = 0;
        const path_w: [*:0]const u16 = @ptrCast(&path_w_buf);

        var desired_access: win.DWORD = 0;
        switch (options.mode) {
            .read_only => desired_access |= win.GENERIC_READ,
            .write_only => desired_access |= win.GENERIC_WRITE,
            .read_write => desired_access |= win.GENERIC_READ | win.GENERIC_WRITE,
        }

        const share_mode = win.FILE_SHARE_READ | win.FILE_SHARE_WRITE | win.FILE_SHARE_DELETE;

        var flags_and_attrs: win.DWORD = win.FILE_ATTRIBUTE_NORMAL;
        if (options.allow_directory) flags_and_attrs |= win.FILE_FLAG_BACKUP_SEMANTICS;

        const handle = win.CreateFileW(
            path_w,
            desired_access,
            share_mode,
            null,
            win.OPEN_EXISTING,
            flags_and_attrs,
            null,
        );
        if (handle == win.INVALID_HANDLE_VALUE) {
            const last_error = std.os.windows.GetLastError();
            if (last_error == .FILE_NOT_FOUND or last_error == .PATH_NOT_FOUND) return error.FileNotFound;
            if (last_error == .ACCESS_DENIED) return error.AccessDenied;
            if (last_error == .SHARING_VIOLATION) return error.FileBusy;
            if (last_error == .PIPE_BUSY) return error.PipeBusy;
            if (last_error == .INVALID_NAME or last_error == .BAD_PATHNAME) return error.BadPathName;
            // ERROR_DIRECTORY = "The directory name is invalid"; closest match
            // for the OpenError set is NotDir.
            if (last_error == .DIRECTORY) return error.NotDir;
            if (last_error == .NOT_ENOUGH_MEMORY or last_error == .OUTOFMEMORY) return error.SystemResources;
            if (last_error == .TOO_MANY_OPEN_FILES) return error.ProcessFdQuotaExceeded;
            if (last_error == .NETNAME_DELETED or last_error == .BAD_NETPATH) return error.NetworkNotFound;
            return error.Unexpected;
        }
        return .{
            .handle = handle,
            .flags = .{ .nonblocking = false },
        };
    }

    fn read(handle: std.posix.fd_t, buffer: []u8) std.Io.Operation.FileReadStreaming.Result {
        const want: u32 = @intCast(@min(buffer.len, std.math.maxInt(u32)));
        var read_count: win.DWORD = 0;
        if (win.ReadFile(handle, buffer.ptr, want, &read_count, null) == .FALSE) {
            const last_error = std.os.windows.GetLastError();
            if (last_error == .BROKEN_PIPE or last_error == .HANDLE_EOF) return error.EndOfStream;
            if (last_error == .NO_DATA) return error.WouldBlock;
            if (last_error == .INVALID_HANDLE) return error.NotOpenForReading;
            if (last_error == .ACCESS_DENIED) return error.AccessDenied;
            if (last_error == .LOCK_VIOLATION) return error.LockViolation;
            if (last_error == .IO_DEVICE or last_error == .CRC or last_error == .NET_WRITE_FAULT) return error.InputOutput;
            return error.Unexpected;
        }
        if (read_count == 0) return error.EndOfStream;
        return read_count;
    }

    fn write(handle: std.posix.fd_t, buffer: []const u8) std.Io.Operation.FileWriteStreaming.Result {
        const want: u32 = @intCast(@min(buffer.len, std.math.maxInt(u32)));
        var written: win.DWORD = 0;
        if (win.WriteFile(handle, buffer.ptr, want, &written, null) == .FALSE) {
            const last_error = std.os.windows.GetLastError();
            if (last_error == .INVALID_USER_BUFFER or last_error == .NOT_ENOUGH_MEMORY or last_error == .NOT_ENOUGH_QUOTA) return error.SystemResources;
            if (last_error == .BROKEN_PIPE or last_error == .NETNAME_DELETED) return error.BrokenPipe;
            if (last_error == .INVALID_HANDLE) return error.NotOpenForWriting;
            if (last_error == .LOCK_VIOLATION) return error.LockViolation;
            if (last_error == .ACCESS_DENIED) return error.AccessDenied;
            if (last_error == .IO_DEVICE or last_error == .CRC or last_error == .NET_WRITE_FAULT) return error.InputOutput;
            if (last_error == .DISK_FULL or last_error == .HANDLE_DISK_FULL) return error.NoSpaceLeft;
            if (last_error == .NO_DATA) return error.WouldBlock;
            return error.Unexpected;
        }
        return written;
    }

    fn pread(handle: std.posix.fd_t, buffer: []u8, offset: u64) std.Io.File.ReadPositionalError!usize {
        const want: u32 = @intCast(@min(buffer.len, std.math.maxInt(u32)));
        var overlapped: win.OVERLAPPED = .{
            .Internal = 0,
            .InternalHigh = 0,
            .DUMMY = .{ .Offset = .{
                .Low = @truncate(offset),
                .High = @truncate(offset >> 32),
            } },
            .hEvent = null,
        };
        var read_count: win.DWORD = 0;
        if (win.ReadFile(handle, buffer.ptr, want, &read_count, &overlapped) == .FALSE) {
            const last_error = std.os.windows.GetLastError();
            if (last_error == .HANDLE_EOF or last_error == .BROKEN_PIPE) return 0;
            if (last_error == .INVALID_HANDLE) return error.NotOpenForReading;
            if (last_error == .ACCESS_DENIED) return error.AccessDenied;
            if (last_error == .LOCK_VIOLATION) return error.LockViolation;
            if (last_error == .IO_DEVICE or last_error == .CRC or last_error == .NET_WRITE_FAULT) return error.InputOutput;
            if (last_error == .NO_DATA) return error.WouldBlock;
            return error.Unexpected;
        }
        return read_count;
    }

    fn close(handle: std.posix.fd_t) void {
        _ = win.CloseHandle(handle);
    }
};

var macos_stderr_lock: std.c.os_unfair_lock = .{};

/// Darwin primitives for `Shim`, issued through libc.
const macos_os = struct {
    fn futexWaitUncancelable(_: ?*anyopaque, ptr: *const u32, expected: u32) void {
        if (builtin.single_threaded) unreachable; // a single-threaded build has no other thread that could wake this waiter
        const flags: std.c.UL = .{ .op = .COMPARE_AND_WAIT, .NO_ERRNO = true };
        const status = std.c.__ulock_wait(flags, ptr, expected, 0);
        if (status >= 0) return;
        const errno: std.c.E = @fromBackingInt(@intCast(-status));
        if (errno == .INTR or errno == .FAULT or errno == .TIMEDOUT) return;
        unreachable; // __ulock_wait on a valid word reports only the errnos accepted above
    }

    fn futexWake(_: ?*anyopaque, ptr: *const u32, max_waiters: u32) void {
        if (max_waiters == 0 or builtin.single_threaded) return;
        const flags: std.c.UL = .{
            .op = .COMPARE_AND_WAIT,
            .NO_ERRNO = true,
            .WAKE_ALL = max_waiters > 1,
        };
        while (true) {
            const status = std.c.__ulock_wake(flags, ptr, 0);
            if (status >= 0) return;
            const errno: std.c.E = @fromBackingInt(@intCast(-status));
            if (errno == .INTR) continue;
            if (errno == .NOENT) return;
            unreachable; // __ulock_wake on a valid word reports only the errnos handled above
        }
    }

    fn lockStderr() void {
        std.c.os_unfair_lock_lock(&macos_stderr_lock);
    }

    fn tryLockStderr() bool {
        return std.c.os_unfair_lock_trylock(&macos_stderr_lock);
    }

    fn unlockStderr() void {
        std.c.os_unfair_lock_unlock(&macos_stderr_lock);
    }

    fn processExecutablePath(_: ?*anyopaque, out_buffer: []u8) std.process.ExecutablePathError!usize {
        var n: u32 = std.math.cast(u32, out_buffer.len) orelse std.math.maxInt(u32);
        const rc = std.c._NSGetExecutablePath(out_buffer.ptr, &n);
        if (rc != 0) return error.NameTooLong;
        // _NSGetExecutablePath writes a NUL-terminated string; n is set to the
        // required buffer size including NUL on overflow, but on success it does
        // not update n. Determine the actual length from the NUL terminator.
        return std.mem.findScalar(u8, out_buffer, 0) orelse out_buffer.len;
    }

    fn dirOpenFile(
        _: ?*anyopaque,
        dir: std.Io.Dir,
        sub_path: []const u8,
        options: std.Io.Dir.OpenFileOptions,
    ) std.Io.File.OpenError!std.Io.File {
        if (std.mem.findScalar(u8, sub_path, 0) != null) return error.BadPathName;
        const sub_path_posix = std.posix.toPosixPath(sub_path) catch return error.NameTooLong;

        var flags: std.c.O = .{
            .ACCMODE = switch (options.mode) {
                .read_only => .RDONLY,
                .write_only => .WRONLY,
                .read_write => .RDWR,
            },
            .CLOEXEC = true,
            .NOCTTY = !options.allow_ctty,
            .NOFOLLOW = !options.follow_symlinks,
        };
        _ = &flags;

        const rc = std.c.openat(dir.handle, &sub_path_posix, flags, @as(std.c.mode_t, 0));
        const errno = std.c.errno(rc);
        if (errno == .SUCCESS) {
            return .{
                .handle = @intCast(rc),
                .flags = .{ .nonblocking = false },
            };
        }
        return posixOpenError(errno);
    }

    fn read(fd: std.posix.fd_t, buffer: []u8) std.Io.Operation.FileReadStreaming.Result {
        while (true) {
            const rc = std.c.read(fd, buffer.ptr, buffer.len);
            if (rc >= 0) return if (rc == 0) error.EndOfStream else @intCast(rc);
            const errno = std.c.errno(rc);
            if (errno == .INTR) continue;
            return posixReadError(errno);
        }
    }

    fn write(fd: std.posix.fd_t, buffer: []const u8) std.Io.Operation.FileWriteStreaming.Result {
        while (true) {
            const rc = std.c.write(fd, buffer.ptr, buffer.len);
            if (rc >= 0) return @intCast(rc);
            const errno = std.c.errno(rc);
            if (errno == .INTR) continue;
            if (errno == .AGAIN) return error.WouldBlock;
            if (errno == .BADF) return error.NotOpenForWriting;
            if (errno == .DQUOT) return error.DiskQuota;
            if (errno == .FBIG) return error.FileTooBig;
            if (errno == .IO) return error.InputOutput;
            if (errno == .NODEV or errno == .NXIO) return error.NoDevice;
            if (errno == .NOSPC) return error.NoSpaceLeft;
            if (errno == .PERM) return error.PermissionDenied;
            if (errno == .PIPE) return error.BrokenPipe;
            return error.Unexpected;
        }
    }

    fn pread(fd: std.posix.fd_t, buffer: []u8, offset: u64) std.Io.File.ReadPositionalError!usize {
        const signed_offset = std.math.cast(i64, offset) orelse return error.Unseekable;
        while (true) {
            const rc = std.c.pread(fd, buffer.ptr, buffer.len, signed_offset);
            if (rc >= 0) return @intCast(rc);
            const errno = std.c.errno(rc);
            if (errno == .INTR) continue;
            return posixPreadError(errno);
        }
    }

    fn close(fd: std.posix.fd_t) void {
        _ = std.c.close(fd);
    }
};
