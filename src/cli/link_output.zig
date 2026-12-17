//! The output executable of a fast dev link, created before the build's
//! compile work and given its name only when it is complete (plan "Output
//! file lifecycle"). The bytes written are the same however the file comes
//! to exist: on Linux as an anonymous file in the destination directory
//! when the filesystem has them, else a named temporary file beside the
//! destination; on macOS and the BSDs a named temporary file, which on
//! macOS may begin as a clone of the cached host record where the
//! filesystem shares blocks; on Windows a named temporary file.
//!
//! The output is written through the compiler host's own system calls,
//! whatever target the executable is for: the patch links write bytes, and
//! this is where the bytes go.
const std = @import("std");
const builtin = @import("builtin");

const Allocator = std.mem.Allocator;
const linux = std.os.linux;

/// The output executable of a fast dev link, written through the compiler
/// host's own system calls.
pub const OutputFile = if (builtin.os.tag == .linux) LinuxOutputFile else if (builtin.os.tag == .windows) WindowsOutputFile else PosixOutputFile;

/// The ways creating, writing or publishing an `OutputFile` can fail.
pub const OutputError = Allocator.Error || error{ AccessDenied, NoSpaceLeft, FileNotFound, Unexpected };

/// The cached host record an output begins as a copy of: its open file,
/// its path, and where in it the host's bytes start.
pub const HostSource = struct {
    handle: std.Io.File.Handle,
    path: []const u8,
    offset: u64,
};

fn failure(errno: anytype) OutputError {
    if (errno == .ACCES or errno == .PERM or errno == .ROFS) return error.AccessDenied;
    if (errno == .NOSPC or errno == .DQUOT) return error.NoSpaceLeft;
    if (errno == .NOENT or errno == .NOTDIR) return error.FileNotFound;
    return error.Unexpected;
}

/// The `attempt`th temporary name beside `dest_path` an output is written
/// under. The name is only ever created exclusively, never opened, followed
/// as a symbolic link or removed while something else has it: when a file
/// already has the name, whether a killed build's or anyone else's, the
/// output takes the next attempt's name instead.
fn tempName(arena: Allocator, dest_path: []const u8, pid: anytype, attempt: u32) Allocator.Error![:0]const u8 {
    const dir = std.fs.path.dirname(dest_path);
    return std.fmt.allocPrintSentinel(arena, "{s}{s}.{s}.{d}.{d}.roc-link", .{ if (dir == null) "" else dir.?, if (dir == null) "" else std.fs.path.sep_str, std.fs.path.basename(dest_path), pid, attempt }, 0);
}

/// A Linux output: an anonymous file where the filesystem has them.
pub const LinuxOutputFile = struct {
    fd: linux.fd_t,
    /// The destination path, NUL-terminated.
    dest: [:0]const u8,
    /// The temporary name the file is linked under before the rename.
    temp: [:0]const u8,
    /// Which of `tempName`'s names `temp` is.
    attempt: u32 = 0,
    /// Whether the file already has `temp` as its name.
    named: bool,
    /// How far from the start `copyHost` and `writeStart` have written.
    written: u64 = 0,
    /// Whether `map` gave out a buffer instead of a mapping of the file,
    /// which `finish` writes back.
    buffered: bool = false,

    pub const Error = OutputError;

    /// Create the output for `dest_path`. Fails when the destination
    /// directory cannot hold it.
    pub fn create(arena: Allocator, dest_path: []const u8) Error!LinuxOutputFile {
        const dir = std.fs.path.dirname(dest_path) orelse ".";
        const dir_z = try arena.dupeSentinel(u8, dir, 0);
        const dest = try arena.dupeSentinel(u8, dest_path, 0);
        const temp = try tempName(arena, dest_path, linux.getpid(), 0);
        const anonymous = linux.openat(linux.AT.FDCWD, dir_z, .{ .ACCMODE = .RDWR, .TMPFILE = true, .DIRECTORY = true, .CLOEXEC = true }, 0o777);
        const anonymous_errno = linux.errno(anonymous);
        if (anonymous_errno == .SUCCESS) return .{ .fd = @intCast(anonymous), .dest = dest, .temp = temp, .named = false };
        // Without anonymous files on this filesystem, a named file stands in.
        if (anonymous_errno != .OPNOTSUPP and anonymous_errno != .ISDIR) return failure(anonymous_errno);
        var self: LinuxOutputFile = .{ .fd = -1, .dest = dest, .temp = temp, .named = true };
        while (true) {
            const named = linux.openat(linux.AT.FDCWD, self.temp, .{ .ACCMODE = .RDWR, .CREAT = true, .EXCL = true, .NOFOLLOW = true, .CLOEXEC = true }, 0o777);
            const errno = linux.errno(named);
            if (errno == .SUCCESS) {
                self.fd = @intCast(named);
                return self;
            }
            if (errno == .INTR) continue;
            if (errno != .EXIST) return failure(errno);
            try self.nextTemp(arena);
        }
    }

    /// Move `temp` on to the next name, when a file already has it.
    fn nextTemp(self: *LinuxOutputFile, arena: Allocator) Allocator.Error!void {
        self.attempt += 1;
        self.temp = try tempName(arena, self.dest, linux.getpid(), self.attempt);
    }

    /// Begin the output as `bytes`, which are `source`'s contents at its
    /// offset. Within one filesystem the kernel copies the file range
    /// itself (a reflink where the filesystem shares blocks); across
    /// filesystems, or on one without the operation, the bytes are written
    /// from `bytes`. The output holds the same bytes either way.
    pub fn copyHost(self: *LinuxOutputFile, _: Allocator, source: HostSource, bytes: []const u8) Error!void {
        var in_offset: i64 = @intCast(source.offset);
        var out_offset: i64 = 0;
        var remaining = bytes.len;
        while (remaining != 0) {
            const rc = linux.copy_file_range(source.handle, &in_offset, self.fd, &out_offset, @min(remaining, 1 << 30), 0);
            const errno = linux.errno(rc);
            if (errno == .INTR) continue;
            if (errno == .XDEV or errno == .OPNOTSUPP or errno == .INVAL) {
                const done: usize = @intCast(out_offset);
                return self.writeAt(bytes[done..], done);
            }
            if (errno != .SUCCESS) return failure(errno);
            if (rc == 0) return error.Unexpected;
            remaining -= rc;
        }
        self.written = @max(self.written, bytes.len);
    }

    /// Write `bytes` at the start of the output.
    pub fn writeStart(self: *LinuxOutputFile, bytes: []const u8) Error!void {
        return self.writeAt(bytes, 0);
    }

    fn writeAt(self: *LinuxOutputFile, bytes: []const u8, at: usize) Error!void {
        var written: usize = 0;
        while (written < bytes.len) {
            const rc = linux.pwrite(self.fd, bytes.ptr + written, bytes.len - written, @intCast(at + written));
            const errno = linux.errno(rc);
            if (errno == .INTR) continue;
            if (errno != .SUCCESS) return failure(errno);
            written += rc;
        }
        self.written = @max(self.written, at + bytes.len);
    }

    /// Set the output's size; bytes it grows by read as zero.
    pub fn resize(self: *LinuxOutputFile, size: u64) Error!void {
        const rc = linux.ftruncate(self.fd, @intCast(size));
        if (linux.errno(rc) != .SUCCESS) return failure(linux.errno(rc));
    }

    /// Map the output's first `size` bytes for writing, with the blocks
    /// behind them allocated first, so a filesystem that runs out of room
    /// fails here instead of faulting a write into the mapping. On a
    /// filesystem without block allocation the bytes go to a buffer that
    /// `finish` writes out, which reports the same failure.
    pub fn map(self: *LinuxOutputFile, size: u64) Error![]u8 {
        const allocated = linux.fallocate(self.fd, 0, 0, @intCast(size));
        const allocated_errno = linux.errno(allocated);
        if (allocated_errno != .SUCCESS and allocated_errno != .OPNOTSUPP) return failure(allocated_errno);
        self.buffered = allocated_errno == .OPNOTSUPP;
        const rc = if (self.buffered)
            linux.mmap(null, @intCast(size), .{ .READ = true, .WRITE = true }, .{ .TYPE = .PRIVATE, .ANONYMOUS = true }, -1, 0)
        else
            linux.mmap(null, @intCast(size), .{ .READ = true, .WRITE = true }, .{ .TYPE = .SHARED }, self.fd, 0);
        if (linux.errno(rc) != .SUCCESS) return failure(linux.errno(rc));
        const start: [*]u8 = @ptrFromInt(rc);
        const bytes = start[0..@intCast(size)];
        if (self.buffered) {
            // The bytes already in the file belong in the buffer too.
            var got: usize = 0;
            while (got < self.written) {
                const read = linux.pread(self.fd, start + got, @intCast(self.written - got), @intCast(got));
                const read_errno = linux.errno(read);
                if (read_errno == .INTR) continue;
                if (read_errno != .SUCCESS) return failure(read_errno);
                if (read == 0) return error.Unexpected;
                got += read;
            }
        }
        return bytes;
    }

    /// Complete the bytes of a mapping `map` made and release it.
    pub fn finish(self: *LinuxOutputFile, bytes: []u8) Error!void {
        defer self.unmap(bytes);
        if (self.buffered) try self.writeAt(bytes, 0);
    }

    /// Release a mapping `map` made without completing the output.
    pub fn unmap(_: *LinuxOutputFile, bytes: []u8) void {
        _ = linux.munmap(bytes.ptr, bytes.len);
    }

    /// Give the complete output its destination name.
    pub fn publish(self: *LinuxOutputFile, arena: Allocator) Error!void {
        if (!self.named) {
            const proc_path = try std.fmt.allocPrintSentinel(arena, "/proc/self/fd/{d}", .{self.fd}, 0);
            while (true) {
                const rc = linux.linkat(linux.AT.FDCWD, proc_path, linux.AT.FDCWD, self.temp, linux.AT.SYMLINK_FOLLOW);
                const errno = linux.errno(rc);
                if (errno == .SUCCESS) break;
                if (errno == .INTR) continue;
                if (errno != .EXIST) return failure(errno);
                try self.nextTemp(arena);
            }
            self.named = true;
        }
        const renamed = linux.renameat(linux.AT.FDCWD, self.temp, linux.AT.FDCWD, self.dest);
        if (linux.errno(renamed) != .SUCCESS) return failure(linux.errno(renamed));
        self.named = false;
        _ = linux.close(self.fd);
        self.fd = -1;
    }

    /// Release an output that will not be published.
    pub fn discard(self: *LinuxOutputFile) void {
        if (self.fd < 0) return;
        _ = linux.close(self.fd);
        self.fd = -1;
        if (self.named) _ = linux.unlinkat(linux.AT.FDCWD, self.temp, 0);
    }
};

extern "c" fn clonefile(src: [*:0]const u8, dst: [*:0]const u8, flags: u32) c_int;

/// A macOS or BSD output: a named temporary file beside the destination.
pub const PosixOutputFile = struct {
    fd: c_int,
    /// The destination path, NUL-terminated.
    dest: [:0]const u8,
    /// The temporary name the file has before the rename.
    temp: [:0]const u8,
    /// Which of `tempName`'s names `temp` is.
    attempt: u32 = 0,
    /// Holds the temporary names.
    arena: Allocator,
    size: u64 = 0,

    pub const Error = OutputError;

    /// Create the output for `dest_path`. Fails when the destination
    /// directory cannot hold it.
    pub fn create(arena: Allocator, dest_path: []const u8) Error!PosixOutputFile {
        const dest = try arena.dupeSentinel(u8, dest_path, 0);
        const temp = try tempName(arena, dest_path, std.c.getpid(), 0);
        var self: PosixOutputFile = .{ .fd = -1, .dest = dest, .temp = temp, .arena = arena };
        try self.open();
        return self;
    }

    /// Create a new, empty file under `temp`, or under a later name when a
    /// file already has it.
    fn open(self: *PosixOutputFile) Error!void {
        while (true) {
            const fd = std.c.open(self.temp, .{ .ACCMODE = .RDWR, .CREAT = true, .EXCL = true, .NOFOLLOW = true, .CLOEXEC = true }, @as(std.c.mode_t, 0o777));
            if (fd >= 0) {
                self.fd = fd;
                self.size = 0;
                return;
            }
            const errno = std.posix.errno(fd);
            if (errno == .INTR) continue;
            if (errno != .EXIST) return failure(errno);
            try self.nextTemp();
        }
    }

    /// Move `temp` on to the next name, when a file already has it.
    fn nextTemp(self: *PosixOutputFile) Allocator.Error!void {
        self.attempt += 1;
        self.temp = try tempName(self.arena, self.dest, std.c.getpid(), self.attempt);
    }

    /// Begin the output as `bytes`, which are `source`'s contents at its
    /// offset. On macOS, where the host starts the record and the
    /// filesystem shares blocks, the output is a clone of the whole record,
    /// so the caller sizes it; elsewhere the bytes are written. The output
    /// holds the same bytes either way.
    pub fn copyHost(self: *PosixOutputFile, gpa: Allocator, source: HostSource, bytes: []const u8) Error!void {
        if (comptime builtin.os.tag != .macos) return self.writeAt(bytes, 0);
        if (source.offset != 0) return self.writeAt(bytes, 0);
        const source_z = try gpa.dupeSentinel(u8, source.path, 0);
        defer gpa.free(source_z);
        // A clone keeps the record's mode; the output is an executable
        // created like any other file, so it takes the mode the file
        // `create` made was given.
        var created: std.c.Stat = undefined;
        const stat = std.c.fstat(self.fd, &created);
        if (stat != 0) return failure(std.posix.errno(stat));
        const mode: std.c.mode_t = created.mode & 0o777;
        // A clone needs a destination that does not exist yet.
        _ = std.c.close(self.fd);
        self.fd = -1;
        _ = std.c.unlink(self.temp);
        const errno = while (true) {
            const rc = clonefile(source_z, self.temp, 0);
            if (rc == 0) break std.posix.E.SUCCESS;
            const clone_errno = std.posix.errno(rc);
            if (clone_errno == .INTR) continue;
            if (clone_errno != .EXIST) break clone_errno;
            try self.nextTemp();
        };
        if (errno == .SUCCESS) {
            const fd = std.c.open(self.temp, .{ .ACCMODE = .RDWR, .NOFOLLOW = true, .CLOEXEC = true }, @as(std.c.mode_t, 0));
            if (fd < 0) return failure(std.posix.errno(fd));
            self.fd = fd;
            const chmod = std.c.fchmod(fd, mode);
            if (chmod != 0) return failure(std.posix.errno(chmod));
            return self.resize(bytes.len);
        }
        if (errno != .OPNOTSUPP and errno != .XDEV and errno != .INVAL) return failure(errno);
        try self.open();
        return self.writeAt(bytes, 0);
    }

    /// Write `bytes` at the start of the output.
    pub fn writeStart(self: *PosixOutputFile, bytes: []const u8) Error!void {
        return self.writeAt(bytes, 0);
    }

    fn writeAt(self: *PosixOutputFile, bytes: []const u8, at: usize) Error!void {
        var written: usize = 0;
        while (written < bytes.len) {
            const rc = std.c.pwrite(self.fd, bytes.ptr + written, bytes.len - written, @intCast(at + written));
            if (rc < 0) {
                const errno = std.posix.errno(rc);
                if (errno == .INTR) continue;
                return failure(errno);
            }
            written += @intCast(rc);
        }
        self.size = @max(self.size, at + bytes.len);
    }

    pub fn resize(self: *PosixOutputFile, size: u64) Error!void {
        const rc = std.c.ftruncate(self.fd, @intCast(size));
        if (rc != 0) return failure(std.posix.errno(rc));
        self.size = size;
    }

    pub fn map(self: *PosixOutputFile, size: u64) Error![]u8 {
        const mapped = std.posix.mmap(null, @intCast(size), .{ .READ = true, .WRITE = true }, .{ .TYPE = .SHARED }, self.fd, 0) catch |err| return switch (err) {
            error.OutOfMemory => error.OutOfMemory,
            else => error.Unexpected,
        };
        return mapped;
    }

    /// Complete the bytes of a mapping `map` made, which are the file's
    /// own pages, and release it.
    pub fn finish(self: *PosixOutputFile, bytes: []u8) Error!void {
        self.unmap(bytes);
    }

    /// Release the mapping. The macOS kernel validates an executable's
    /// pages against its signature as it reads them from the file, so the
    /// pages the mapping dirtied are written back and dropped from the
    /// cache first; a page left cached from the write would fail that
    /// validation.
    pub fn unmap(_: *PosixOutputFile, bytes: []u8) void {
        const memory: []align(std.heap.page_size_min) u8 = @alignCast(bytes);
        if (comptime builtin.os.tag == .macos) std.posix.msync(memory, std.c.MSF.SYNC | std.c.MSF.INVALIDATE) catch {};
        std.posix.munmap(memory);
    }

    /// Give the complete output its destination name.
    pub fn publish(self: *PosixOutputFile, _: Allocator) Error!void {
        const rc = std.c.rename(self.temp, self.dest);
        if (rc != 0) return failure(std.posix.errno(rc));
        _ = std.c.close(self.fd);
        self.fd = -1;
    }

    /// Release an output that will not be published.
    pub fn discard(self: *PosixOutputFile) void {
        if (self.fd < 0) return;
        _ = std.c.close(self.fd);
        self.fd = -1;
        _ = std.c.unlink(self.temp);
    }
};

/// The Win32 calls an output on Windows is written with.
const win32 = struct {
    const HANDLE = std.os.windows.HANDLE;
    const DWORD = u32;
    const BOOL = c_int;
    const GENERIC_READ: DWORD = 0x8000_0000;
    const GENERIC_WRITE: DWORD = 0x4000_0000;
    const FILE_SHARE_READ: DWORD = 0x1;
    const FILE_SHARE_DELETE: DWORD = 0x4;
    const CREATE_NEW: DWORD = 1;
    const FILE_ATTRIBUTE_NORMAL: DWORD = 0x80;
    const PAGE_READONLY: DWORD = 0x02;
    const PAGE_READWRITE: DWORD = 0x04;
    const MEM_COMMIT: DWORD = 0x1000;
    const MEM_RESERVE: DWORD = 0x2000;
    const MEM_RELEASE: DWORD = 0x8000;
    const FILE_MAP_READ: DWORD = 0x04;
    const FILE_BEGIN: DWORD = 0;
    const MOVEFILE_REPLACE_EXISTING: DWORD = 0x1;
    const ERROR_FILE_NOT_FOUND: DWORD = 2;
    const ERROR_PATH_NOT_FOUND: DWORD = 3;
    const ERROR_ACCESS_DENIED: DWORD = 5;
    const ERROR_SHARING_VIOLATION: DWORD = 32;
    const ERROR_FILE_EXISTS: DWORD = 80;
    const ERROR_HANDLE_DISK_FULL: DWORD = 39;
    const ERROR_DISK_FULL: DWORD = 112;
    const OVERLAPPED = extern struct { internal: usize = 0, internal_high: usize = 0, offset: DWORD, offset_high: DWORD, event: ?HANDLE = null };

    extern "kernel32" fn CreateFileW(name: [*:0]const u16, access: DWORD, share: DWORD, security: ?*anyopaque, disposition: DWORD, flags: DWORD, template: ?HANDLE) callconv(.winapi) HANDLE;
    extern "kernel32" fn WriteFile(file: HANDLE, buffer: [*]const u8, count: DWORD, written: ?*DWORD, overlapped: ?*OVERLAPPED) callconv(.winapi) BOOL;
    extern "kernel32" fn SetFilePointerEx(file: HANDLE, distance: i64, new_position: ?*i64, method: DWORD) callconv(.winapi) BOOL;
    extern "kernel32" fn SetEndOfFile(file: HANDLE) callconv(.winapi) BOOL;
    extern "kernel32" fn CloseHandle(handle: HANDLE) callconv(.winapi) BOOL;
    extern "kernel32" fn DeleteFileW(name: [*:0]const u16) callconv(.winapi) BOOL;
    extern "kernel32" fn MoveFileExW(from: [*:0]const u16, to: [*:0]const u16, flags: DWORD) callconv(.winapi) BOOL;
    extern "kernel32" fn CreateFileMappingW(file: HANDLE, attributes: ?*anyopaque, protect: DWORD, size_high: DWORD, size_low: DWORD, name: ?[*:0]const u16) callconv(.winapi) ?HANDLE;
    extern "kernel32" fn MapViewOfFile(mapping: HANDLE, access: DWORD, offset_high: DWORD, offset_low: DWORD, size: usize) callconv(.winapi) ?[*]u8;
    extern "kernel32" fn UnmapViewOfFile(address: *const anyopaque) callconv(.winapi) BOOL;
    extern "kernel32" fn ReadFile(file: HANDLE, buffer: [*]u8, count: DWORD, read: ?*DWORD, overlapped: ?*OVERLAPPED) callconv(.winapi) BOOL;
    extern "kernel32" fn VirtualAlloc(address: ?*anyopaque, size: usize, allocation: DWORD, protect: DWORD) callconv(.winapi) ?[*]u8;
    extern "kernel32" fn VirtualFree(address: *anyopaque, size: usize, free_type: DWORD) callconv(.winapi) BOOL;
    extern "kernel32" fn GetLastError() callconv(.winapi) DWORD;
    extern "kernel32" fn GetCurrentProcessId() callconv(.winapi) DWORD;
    extern "kernel32" fn Sleep(milliseconds: DWORD) callconv(.winapi) void;

    fn failure(code: DWORD) OutputError {
        if (code == ERROR_ACCESS_DENIED or code == ERROR_SHARING_VIOLATION) return error.AccessDenied;
        if (code == ERROR_DISK_FULL or code == ERROR_HANDLE_DISK_FULL) return error.NoSpaceLeft;
        if (code == ERROR_FILE_NOT_FOUND or code == ERROR_PATH_NOT_FOUND) return error.FileNotFound;
        return error.Unexpected;
    }
};

/// Backoff for a Windows call that a filter driver can transiently deny: the
/// delay doubles from 10 ms up to 250 ms, for about 5 s in all. Defender has
/// held a freshly written executable for over 2 s (#13127), and the cap keeps
/// the wait close to however long it actually holds it.
const WindowsRetry = struct {
    waited_ms: u32 = 0,
    delay_ms: u32 = 10,

    /// Sleep before the next try, or return false once the budget is spent.
    fn wait(self: *WindowsRetry) bool {
        if (self.waited_ms >= 5000) return false;
        win32.Sleep(self.delay_ms);
        self.waited_ms += self.delay_ms;
        self.delay_ms = @min(self.delay_ms * 2, 250);
        return true;
    }
};

/// A Windows output: a named temporary file beside the destination. Filter
/// drivers (Defender, EDR agents) can transiently hold a just-created file
/// open and deny access to it, so creating and renaming retry with a
/// backoff.
///
/// `map` gives out a buffer rather than a view of the file, and `finish`
/// writes it in one sequential write. Windows writes a file back to disk
/// several times more slowly when it was filled through a mapped view in
/// parallel than when it was written in one pass, and starting the program
/// waits for that write-back.
pub const WindowsOutputFile = struct {
    handle: ?win32.HANDLE,
    /// The destination path.
    dest: [:0]const u8,
    dest_w: [:0]const u16,
    /// The temporary name the file has before the rename.
    temp_w: [:0]const u16,
    /// How far from the start `copyHost` and `writeStart` have written.
    written: u64 = 0,

    pub const Error = OutputError;

    /// Create the output for `dest_path`. Fails when the destination
    /// directory cannot hold it.
    pub fn create(arena: Allocator, dest_path: []const u8) Error!WindowsOutputFile {
        const dest = try arena.dupeSentinel(u8, dest_path, 0);
        const dest_w = std.unicode.wtf8ToWtf16LeAllocZ(arena, dest) catch |err| return switch (err) {
            error.OutOfMemory => error.OutOfMemory,
            error.InvalidWtf8 => error.FileNotFound,
        };
        var attempt: u32 = 0;
        var temp_w = try tempNameW(arena, dest, attempt);
        var retry: WindowsRetry = .{};
        while (true) {
            const handle = win32.CreateFileW(temp_w, win32.GENERIC_READ | win32.GENERIC_WRITE, win32.FILE_SHARE_READ | win32.FILE_SHARE_DELETE, null, win32.CREATE_NEW, win32.FILE_ATTRIBUTE_NORMAL, null);
            if (handle != std.os.windows.INVALID_HANDLE_VALUE) return .{ .handle = handle, .dest = dest, .dest_w = dest_w, .temp_w = temp_w };
            const code = win32.GetLastError();
            if (code == win32.ERROR_FILE_EXISTS) {
                attempt += 1;
                temp_w = try tempNameW(arena, dest, attempt);
                continue;
            }
            const err = win32.failure(code);
            switch (err) {
                error.AccessDenied => if (!retry.wait()) return err,
                error.NoSpaceLeft, error.FileNotFound, error.Unexpected, error.OutOfMemory => return err,
            }
        }
    }

    fn tempNameW(arena: Allocator, dest_path: []const u8, attempt: u32) Error![:0]const u16 {
        const temp = try tempName(arena, dest_path, win32.GetCurrentProcessId(), attempt);
        return std.unicode.wtf8ToWtf16LeAllocZ(arena, temp) catch |err| switch (err) {
            error.OutOfMemory => error.OutOfMemory,
            error.InvalidWtf8 => error.FileNotFound,
        };
    }

    /// Begin the output as `bytes`, the host's bytes of `source`.
    pub fn copyHost(self: *WindowsOutputFile, _: Allocator, _: HostSource, bytes: []const u8) Error!void {
        return self.writeAt(bytes, 0);
    }

    /// Write `bytes` at the start of the output.
    pub fn writeStart(self: *WindowsOutputFile, bytes: []const u8) Error!void {
        return self.writeAt(bytes, 0);
    }

    fn writeAt(self: *WindowsOutputFile, bytes: []const u8, at: usize) Error!void {
        var written: usize = 0;
        while (written < bytes.len) {
            const position: u64 = at + written;
            var overlapped: win32.OVERLAPPED = .{ .offset = @truncate(position), .offset_high = @truncate(position >> 32) };
            var count: win32.DWORD = 0;
            const chunk: win32.DWORD = @intCast(@min(bytes.len - written, 1 << 30));
            if (win32.WriteFile(self.handle.?, bytes.ptr + written, chunk, &count, &overlapped) == 0) return win32.failure(win32.GetLastError());
            if (count == 0) return error.Unexpected;
            written += count;
        }
        self.written = @max(self.written, at + bytes.len);
    }

    /// Set the output's size, so a disk without room for it fails here.
    pub fn resize(self: *WindowsOutputFile, size: u64) Error!void {
        if (win32.SetFilePointerEx(self.handle.?, @intCast(size), null, win32.FILE_BEGIN) == 0) return win32.failure(win32.GetLastError());
        if (win32.SetEndOfFile(self.handle.?) == 0) return win32.failure(win32.GetLastError());
    }

    /// A buffer of the output's first `size` bytes: the bytes written so
    /// far, then zeros.
    pub fn map(self: *WindowsOutputFile, size: u64) Error![]u8 {
        // Committed pages read as zero.
        const start = win32.VirtualAlloc(null, @intCast(size), win32.MEM_COMMIT | win32.MEM_RESERVE, win32.PAGE_READWRITE) orelse return error.OutOfMemory;
        const bytes = start[0..@intCast(size)];
        errdefer self.unmap(bytes);
        var got: usize = 0;
        while (got < self.written) {
            var overlapped: win32.OVERLAPPED = .{ .offset = @truncate(got), .offset_high = @truncate(@as(u64, got) >> 32) };
            var count: win32.DWORD = 0;
            const chunk: win32.DWORD = @intCast(@min(self.written - got, 1 << 30));
            if (win32.ReadFile(self.handle.?, start + got, chunk, &count, &overlapped) == 0) return win32.failure(win32.GetLastError());
            if (count == 0) return error.Unexpected;
            got += count;
        }
        return bytes;
    }

    /// Write the buffer `map` gave out to the file and release it.
    pub fn finish(self: *WindowsOutputFile, bytes: []u8) Error!void {
        defer self.unmap(bytes);
        try self.writeAt(bytes, 0);
    }

    /// Release a buffer `map` gave out without completing the output.
    pub fn unmap(_: *WindowsOutputFile, bytes: []u8) void {
        _ = win32.VirtualFree(bytes.ptr, 0, win32.MEM_RELEASE);
    }

    /// Give the complete output its destination name.
    pub fn publish(self: *WindowsOutputFile, _: Allocator) Error!void {
        if (self.handle) |handle| _ = win32.CloseHandle(handle);
        self.handle = null;
        var retry: WindowsRetry = .{};
        while (true) {
            if (win32.MoveFileExW(self.temp_w, self.dest_w, win32.MOVEFILE_REPLACE_EXISTING) != 0) return;
            const err = win32.failure(win32.GetLastError());
            switch (err) {
                error.AccessDenied => if (!retry.wait()) return err,
                error.NoSpaceLeft, error.FileNotFound, error.Unexpected, error.OutOfMemory => return err,
            }
        }
    }

    /// Release an output that will not be published.
    pub fn discard(self: *WindowsOutputFile) void {
        const handle = self.handle orelse return;
        _ = win32.CloseHandle(handle);
        self.handle = null;
        _ = win32.DeleteFileW(self.temp_w);
    }
};

/// Map `size` bytes of an open file read-only, for a cached record.
pub fn mapReadOnly(handle: std.Io.File.Handle, size: usize) error{MapFailed}![]align(std.heap.page_size_min) u8 {
    if (comptime builtin.os.tag == .windows) {
        const mapping = win32.CreateFileMappingW(handle, null, win32.PAGE_READONLY, 0, 0, null) orelse return error.MapFailed;
        // The view keeps the mapping object alive.
        defer _ = win32.CloseHandle(mapping);
        const view = win32.MapViewOfFile(mapping, win32.FILE_MAP_READ, 0, 0, size) orelse return error.MapFailed;
        return @alignCast(view[0..size]);
    }
    return std.posix.mmap(null, size, .{ .READ = true }, .{ .TYPE = .PRIVATE }, handle, 0) catch error.MapFailed;
}

/// Release a mapping `mapReadOnly` made.
pub fn unmapReadOnly(mapping: []align(std.heap.page_size_min) const u8) void {
    if (comptime builtin.os.tag == .windows) {
        _ = win32.UnmapViewOfFile(mapping.ptr);
        return;
    }
    std.posix.munmap(mapping);
}

test {
    std.testing.refAllDecls(OutputFile);
}

test "the temporary name sits beside the destination" {
    var arena_state = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    const sep = std.fs.path.sep_str;
    try std.testing.expectEqualStrings("out" ++ sep ++ ".app.7.0.roc-link", try tempName(arena, "out" ++ sep ++ "app", 7, 0));
    try std.testing.expectEqualStrings(".app.7.2.roc-link", try tempName(arena, "app", 7, 2));
}

test "an output never touches a file that already has its temporary name" {
    var arena_state = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const dir = try tmp.dir.realPathFileAlloc(std.testing.io, ".", arena);
    const dest = try std.fs.path.join(arena, &.{ dir, "app" });

    // Someone else's file under the first temporary name the output would
    // take.
    const pid = if (builtin.os.tag == .windows) win32.GetCurrentProcessId() else if (builtin.os.tag == .linux) linux.getpid() else std.c.getpid();
    const planted = std.fs.path.basename(try tempName(arena, dest, pid, 0));
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = planted, .data = "not yours" });

    var output = try OutputFile.create(arena, dest);
    try output.writeStart("output");
    try output.publish(arena);

    const kept = try tmp.dir.readFileAlloc(std.testing.io, planted, arena, .limited(64));
    try std.testing.expectEqualStrings("not yours", kept);
    const published = try tmp.dir.readFileAlloc(std.testing.io, "app", arena, .limited(64));
    try std.testing.expectEqualStrings("output", published);
}
