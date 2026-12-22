//! Process coordination utilities for shared memory
//! Handles communication of shared memory info between parent and child processes

const std = @import("std");
const Allocator = std.mem.Allocator;
const platform = @import("platform.zig");
const isolated = @import("isolated.zig");

/// Information about shared memory file descriptor or handle
pub const FdInfo = struct {
    fd_str: []u8,
    size: usize,
    /// The page size the parent process observed. Both processes run on the
    /// same kernel, so this is the child's page size too, and taking it from
    /// the parent keeps the child from needing its own way to ask -- on Linux
    /// the only way to ask is `getauxval`, which a child that links no libc
    /// and starts without Zig's startup code cannot answer.
    page_size: usize,
    /// Present when the parent started this process to run isolated effects.
    isolated: ?isolated.Assignment = null,

    pub fn deinit(self: *FdInfo, allocator: std.mem.Allocator) void {
        allocator.free(self.fd_str);
    }
};

/// Errors that can occur during coordination
pub const CoordinationError = error{
    FdInfoReadFailed,
    HandleParsingFailed,
    ArgumentsInvalid,
    FileNotFound,
    FileReadFailed,
    AllocationFailed,
};

/// Read shared memory coordination info, written by the parent `roc` process
/// as a file next to the executable's temp directory.
///
/// Windows used to receive this on the command line instead. That leaked the
/// handle and size into the child's argv, where a platform host cannot
/// distinguish them from the user's arguments and hands them to the Roc
/// application -- so `roc --opt=interpreter app.roc` gave the app three args
/// rather than one. Both platforms now use the same out-of-band file.
pub fn readFdInfo(allocator: std.mem.Allocator, io: std.Io) CoordinationError!FdInfo {
    return readFdInfoFromFile(allocator, io);
}

/// Parse platform-specific handle from string
pub fn parseHandle(handle_str: []const u8) CoordinationError!platform.Handle {
    if (comptime platform.is_windows) {
        const handle_uint = std.fmt.parseInt(usize, handle_str, 10) catch {
            return error.HandleParsingFailed;
        };
        return @as(platform.Handle, @ptrFromInt(handle_uint));
    } else {
        const fd = std.fmt.parseInt(c_int, handle_str, 10) catch {
            return error.HandleParsingFailed;
        };
        return fd;
    }
}

/// Read the fd/handle and size from the coordination file the parent wrote
/// next to the executable's temp directory. Used on every platform.
fn readFdInfoFromFile(allocator: std.mem.Allocator, io: std.Io) CoordinationError!FdInfo {
    // Get our own executable path
    const exe_path = std.process.executablePathAlloc(io, allocator) catch |err| switch (err) {
        error.OutOfMemory => return error.AllocationFailed,
        error.AccessDenied,
        error.AntivirusInterference,
        error.BadPathName,
        error.Canceled,
        error.DeviceBusy,
        error.FileNotFound,
        error.FileSystem,
        error.FileTooBig,
        error.InputOutput,
        error.IsDir,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotDir,
        error.NotLink,
        error.OperationUnsupported,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ProcessNotFound,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.UnrecognizedVolume,
        => {
            std.log.err("Failed to get executable path", .{});
            return error.FdInfoReadFailed;
        },
    };
    defer allocator.free(exe_path);

    // The launcher owns the executable directory and publishes its sibling
    // coordination file before spawning this process. The storage layout is
    // not part of this IPC protocol.
    const exe_dir = std.fs.path.dirname(exe_path) orelse {
        std.log.err("Invalid executable path: no directory component", .{});
        return error.FdInfoReadFailed;
    };

    // Construct the fd file path by appending .txt to the directory path
    var dir_path = exe_dir;
    while (dir_path.len > 0 and (dir_path[dir_path.len - 1] == '/' or dir_path[dir_path.len - 1] == '\\')) {
        dir_path = dir_path[0 .. dir_path.len - 1];
    }

    const fd_file_path = std.fmt.allocPrint(allocator, "{s}.txt", .{dir_path}) catch {
        std.log.err("Failed to format fd file path", .{});
        return error.AllocationFailed;
    };
    defer allocator.free(fd_file_path);

    // Read the file
    const content = std.Io.Dir.cwd().readFileAlloc(io, fd_file_path, allocator, .limited(128)) catch |err| switch (err) {
        error.OutOfMemory => return error.AllocationFailed,
        error.AccessDenied,
        error.AntivirusInterference,
        error.BadPathName,
        error.Canceled,
        error.ConnectionResetByPeer,
        error.DeviceBusy,
        error.FileBusy,
        error.FileLocksUnsupported,
        error.FileNotFound,
        error.FileTooBig,
        error.InputOutput,
        error.IsDir,
        error.LockViolation,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotDir,
        error.NotOpenForReading,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.SocketUnconnected,
        error.StreamTooLong,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.WouldBlock,
        => {
            std.log.err("Failed to read fd file at '{s}'", .{fd_file_path});
            return error.FileReadFailed;
        },
    };
    defer allocator.free(content);

    // Parse the content: first line is fd, second line is size, third is page
    // size. An isolated-effects process has two more: the control block's
    // offset and this process's slot.
    var lines = std.mem.tokenizeScalar(u8, content, '\n');
    const fd_line = lines.next() orelse {
        std.log.err("Invalid fd file format: missing fd line", .{});
        return error.FdInfoReadFailed;
    };
    const size_line = lines.next() orelse {
        std.log.err("Invalid fd file format: missing size line", .{});
        return error.FdInfoReadFailed;
    };
    const page_size_line = lines.next() orelse {
        std.log.err("Invalid fd file format: missing page size line", .{});
        return error.FdInfoReadFailed;
    };

    const fd_str = allocator.dupe(u8, std.mem.trim(u8, fd_line, " \r\t")) catch {
        std.log.err("Failed to duplicate fd string", .{});
        return error.AllocationFailed;
    };

    const size = std.fmt.parseInt(usize, std.mem.trim(u8, size_line, " \r\t"), 10) catch {
        std.log.err("Failed to parse size from '{s}'", .{size_line});
        allocator.free(fd_str);
        return error.FdInfoReadFailed;
    };

    const page_size = std.fmt.parseInt(usize, std.mem.trim(u8, page_size_line, " \r\t"), 10) catch {
        std.log.err("Failed to parse page size from '{s}'", .{page_size_line});
        allocator.free(fd_str);
        return error.FdInfoReadFailed;
    };

    const assignment: ?isolated.Assignment = if (lines.next()) |control_line| assignment: {
        const slot_line = lines.next() orelse {
            std.log.err("Invalid fd file format: missing isolated slot line", .{});
            allocator.free(fd_str);
            return error.FdInfoReadFailed;
        };
        const control_offset = std.fmt.parseInt(usize, std.mem.trim(u8, control_line, " \r\t"), 10) catch {
            std.log.err("Failed to parse isolated control offset from '{s}'", .{control_line});
            allocator.free(fd_str);
            return error.FdInfoReadFailed;
        };
        const slot = std.fmt.parseInt(u32, std.mem.trim(u8, slot_line, " \r\t"), 10) catch {
            std.log.err("Failed to parse isolated slot from '{s}'", .{slot_line});
            allocator.free(fd_str);
            return error.FdInfoReadFailed;
        };
        break :assignment .{ .control_offset = control_offset, .slot = slot };
    } else null;

    return FdInfo{
        .fd_str = fd_str,
        .size = size,
        .page_size = page_size,
        .isolated = assignment,
    };
}
