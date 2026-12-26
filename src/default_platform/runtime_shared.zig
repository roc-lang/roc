//! Declarations every default app platform runtime uses unchanged, whatever
//! operating system it targets.
//!
//! Nothing here reaches the kernel or a C runtime by itself, so each per-OS
//! runtime root can import this file directly. `Output` does so only through
//! the operations its runtime gives it.

const std = @import("std");

/// One source-level frame of a crash's Roc call stack, as compiled code passes
/// it to the runtime.
pub const SourceFrame = extern struct {
    name_ptr: [*]const u8,
    name_len: usize,
    file_ptr: [*]const u8,
    file_len: usize,
    line: u32,
    column: u32,
};

/// What a runtime writes to stderr when the program overflows its stack.
pub const stack_overflow_message = "Roc application overflowed its stack memory\n\n";

/// The alignment an allocation is given: at least a word, so its header words
/// are themselves aligned.
pub fn normalizedAlignment(alignment: usize) usize {
    return @max(alignment, @alignOf(usize));
}

/// Rounds `value` up to a multiple of `alignment`, which is a power of two.
pub fn alignForward(value: usize, alignment: usize) usize {
    return (value + alignment - 1) & ~(alignment - 1);
}

/// Formats `value` in decimal into the end of `buf`, returning the digits.
pub fn formatUnsigned(buf: *[20]u8, value: u64) []const u8 {
    var index = buf.len;
    var n = value;
    while (true) {
        index -= 1;
        buf[index] = '0' + @as(u8, @intCast(n % 10));
        n /= 10;
        if (n == 0) break;
    }
    return buf[index..];
}

/// The outcome of one write call: how many bytes it took, or its errno.
pub fn WriteResult(comptime Errno: type) type {
    return union(enum) {
        written: usize,
        failed: Errno,
    };
}

/// Writes to stdout and stderr through the operations of `os`:
///
/// - `Errno`: the target's errno enum.
/// - `write(fd, bytes) WriteResult(Errno)`: one write call.
/// - `waitWritable(fd) void`: called after a write failed with `EAGAIN`, blocks
///   until a write to `fd` can make progress.
/// - `exit(code) noreturn`: ends the process.
pub fn Output(comptime os: type) type {
    return struct {
        const stdout_fd = 1;
        const stderr_fd = 2;

        /// Writes `echo!`'s text to stdout. A reader that closed the pipe ends
        /// the program successfully, and any other failure ends it with status
        /// 1 and a message, exactly as the interpreter's `echo!` does
        /// (`handleStdoutError` in `src/echo_platform/mod.zig`).
        pub fn echo(bytes: []const u8) void {
            const errno = writeAll(stdout_fd, bytes) orelse return;
            if (errno == .PIPE) os.exit(0);
            writeStderr("echo!: stdout write failed: error.");
            writeStderr(writeErrorName(errno));
            writeStderr("\n");
            os.exit(1);
        }

        /// Writes `bytes` to stderr. A failure is dropped, because stderr is
        /// where it would be reported.
        pub fn writeStderr(bytes: []const u8) void {
            _ = writeAll(stderr_fd, bytes);
        }

        /// Writes all of `bytes`, however many write calls that takes. Returns
        /// null when every byte was written, or the errno that stopped it.
        fn writeAll(fd: i32, bytes: []const u8) ?os.Errno {
            var remaining = bytes;
            while (remaining.len != 0) {
                switch (os.write(fd, remaining)) {
                    .written => |len| {
                        // Retrying a write that took nothing might never end.
                        if (len == 0) return .IO;
                        remaining = remaining[len..];
                    },
                    .failed => |errno| {
                        if (errno == .INTR) continue;
                        if (errno != .AGAIN) return errno;
                        // Stdout and stderr can be non-blocking without the
                        // program's doing: whoever shares the open file sets it.
                        os.waitWritable(fd);
                    },
                }
            }
            return null;
        }

        /// The name of the `std.Io.File.Writer.Error` the interpreter reports
        /// for a write that failed with `errno`.
        fn writeErrorName(errno: os.Errno) []const u8 {
            const names = [_]struct { os.Errno, []const u8 }{
                .{ .ACCES, "AccessDenied" },
                .{ .BADF, "NotOpenForWriting" },
                .{ .BUSY, "DeviceBusy" },
                .{ .DQUOT, "DiskQuota" },
                .{ .FBIG, "FileTooBig" },
                .{ .IO, "InputOutput" },
                .{ .NOSPC, "NoSpaceLeft" },
                .{ .PERM, "PermissionDenied" },
            };
            for (names) |entry| {
                if (entry[0] == errno) return entry[1];
            }
            return "Unexpected";
        }
    };
}

/// An operating system whose write calls have the outcomes a test lists.
const ScriptedOs = struct {
    pub const Errno = enum { SUCCESS, ACCES, AGAIN, BADF, BUSY, DQUOT, FBIG, INTR, IO, NOSPC, PERM, PIPE };

    var outcomes: []const WriteResult(Errno) = &.{};
    var taken: [16]u8 = undefined;
    var taken_len: usize = 0;
    var waits: usize = 0;

    fn start(script: []const WriteResult(Errno)) void {
        outcomes = script;
        taken_len = 0;
        waits = 0;
    }

    pub fn write(_: i32, bytes: []const u8) WriteResult(Errno) {
        const outcome = outcomes[0];
        outcomes = outcomes[1..];
        switch (outcome) {
            .written => |len| {
                @memcpy(taken[taken_len..][0..len], bytes[0..len]);
                taken_len += len;
            },
            .failed => {},
        }
        return outcome;
    }

    pub fn waitWritable(_: i32) void {
        waits += 1;
    }

    pub fn exit(_: u8) noreturn {
        unreachable; // these tests make no write that ends the process
    }
};

test "a write that is interrupted, would block or is partial loses nothing" {
    ScriptedOs.start(&.{
        .{ .failed = .INTR },
        .{ .written = 4 },
        .{ .failed = .AGAIN },
        .{ .failed = .INTR },
        .{ .written = 1 },
        .{ .failed = .AGAIN },
        .{ .written = 5 },
    });
    try std.testing.expectEqual(null, Output(ScriptedOs).writeAll(1, "0123456789"));
    try std.testing.expectEqualStrings("0123456789", ScriptedOs.taken[0..ScriptedOs.taken_len]);
    try std.testing.expectEqual(2, ScriptedOs.waits);
    try std.testing.expectEqual(0, ScriptedOs.outcomes.len);
}

test "a write that fails for good stops and returns its errno" {
    ScriptedOs.start(&.{ .{ .written = 4 }, .{ .failed = .NOSPC } });
    try std.testing.expectEqual(.NOSPC, Output(ScriptedOs).writeAll(1, "0123456789"));
    try std.testing.expectEqualStrings("0123", ScriptedOs.taken[0..ScriptedOs.taken_len]);

    ScriptedOs.start(&.{.{ .written = 0 }});
    try std.testing.expectEqual(.IO, Output(ScriptedOs).writeAll(1, "0123456789"));
}
