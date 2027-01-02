//! Ends the processes Roc starts when Roc itself is told to end, and reports
//! what was still running when a build or test run is interrupted.
//!
//! A signal sent to Roc's process ID reaches only Roc, so every child process
//! is registered here for as long as it runs. A signal that asks Roc to end is
//! then handled on behalf of the registered children: see `Kind`.
//!
//! While a command builds or runs tests (`beginReporting`), such a signal also
//! makes Roc print the work in progress (`base.in_progress`) before it ends.
//! The work that hangs is usually compiled Roc code running on a thread of
//! this process, which cannot be asked to stop, so nothing waits for the
//! threads at work: the handler wakes a thread of its own that prints the
//! report, ends the children, and ends Roc by the signal.
//!
//! The registry is a list guarded by a spin lock, because the signal handler
//! reads it. A thread that takes the lock blocks the handled signals first, so
//! the handler never waits for the thread it interrupted.
//!
//! A `--watch` compiler child is ended by its watching `roc` with a signal of
//! the watcher's choosing, which need not be the one the watcher received, so
//! the watcher first writes the signal it received to a pipe the child reads
//! (`ReasonPipe`, `setReasonSource`): the child's report names that signal,
//! and a child ended for a restart, with no signal received, reports nothing.
//!
//! Windows has none of these signals, so there the registry only serves to end
//! the children that Roc itself wants ended, and the report is printed from a
//! console control handler.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");

const posix = std.posix;
const is_windows = builtin.os.tag == .windows;

/// What a signal that asks Roc to end does to a child process.
pub const Kind = enum {
    /// The user's running program. The signal is passed on to it, and Roc
    /// keeps waiting: the program decides what the signal means.
    app,
    /// Another `roc` process working for this one. It ends along with Roc, and
    /// ends the processes it started itself.
    compiler,
    /// An executable that `roc test` runs. It ends along with Roc.
    test_program,
    /// The executable of an input to the interactive REPL. An interrupt is for
    /// the input alone and leaves the REPL running, as with `app`. Any other
    /// signal ends it along with Roc.
    repl_input,

    fn decidesItself(self: Kind, signal: posix.SIG) bool {
        return switch (self) {
            .app => true,
            .compiler, .test_program => false,
            .repl_input => signal == .INT,
        };
    }

    /// Whether the child is a program Roc built and now runs for the user,
    /// which makes Roc's own work in progress beside the point.
    fn isBuiltProgram(self: Kind) bool {
        return switch (self) {
            .app, .repl_input => true,
            .compiler, .test_program => false,
        };
    }
};

/// The signals that ask a process to end and that a process can handle.
const handled_signals = if (is_windows) [_]posix.SIG{} else [_]posix.SIG{ .INT, .TERM, .HUP, .QUIT };

/// The signal that asks for the report and nothing else (Ctrl+T on the
/// terminals of macOS and the BSDs), where the system has one.
const info_signal: ?posix.SIG = if (builtin.os.tag.isDarwin() or
    builtin.os.tag == .freebsd or
    builtin.os.tag == .netbsd or
    builtin.os.tag == .openbsd or
    builtin.os.tag == .dragonfly) .INFO else null;

/// The pipe that tells a `--watch` compiler child why its watching `roc` ends
/// it (`setReasonSource`). Each spawn gets a pipe of its own.
pub const ReasonPipe = struct {
    /// The end the child inherits, and passes to `setReasonSource`.
    read: Fd = -1,
    /// The end the watching `roc` writes to, which no other process inherits
    /// and which never blocks: a handler writes to it.
    write: Fd = -1,

    const Fd = if (is_windows) c_int else posix.fd_t;

    /// No pipe, for a child that reports nothing.
    pub const none: ReasonPipe = .{};

    pub fn open() std.Io.Threaded.PipeError!ReasonPipe {
        if (comptime is_windows) unreachable; // Windows has no signals to name
        const fds = try std.Io.Threaded.pipe2(.{});
        const pipe: ReasonPipe = .{ .read = fds[0], .write = fds[1] };
        const write_flags = std.c.fcntl(pipe.write, std.c.F.GETFL);
        const nonblock: u32 = @bitCast(std.c.O{ .NONBLOCK = true });
        if (std.c.fcntl(pipe.write, std.c.F.SETFD, @as(c_int, std.c.FD_CLOEXEC)) == -1 or
            write_flags == -1 or
            std.c.fcntl(pipe.write, std.c.F.SETFL, write_flags | @as(c_int, @bitCast(nonblock))) == -1)
        {
            pipe.close();
            return error.Unexpected;
        }
        return pipe;
    }

    /// Close both ends, for a pipe no child was spawned with.
    pub fn close(self: ReasonPipe) void {
        if (comptime is_windows) return;
        if (self.read != -1) _ = std.c.close(self.read);
        if (self.write != -1) _ = std.c.close(self.write);
    }
};

/// A child process, registered from the start of its spawn until `release`.
/// The registry points to it, so it must not move in between.
pub const Child = struct {
    kind: Kind,
    /// Null until the process has started, and again once it has exited.
    id: ?std.process.Child.Id = null,
    next: ?*Child = null,
    /// The pipe that tells a `--watch` compiler child why it is ended, if it
    /// has one: the read end until the spawn finishes, and the write end until
    /// `release`.
    reason: ReasonPipe = .none,

    /// Register the child just before spawning its process. Exactly one of
    /// `started` and `spawnFailed` must follow the spawn: signals that arrive in
    /// between are held back until then.
    pub fn beginSpawn(self: *Child) void {
        while (true) : (std.Thread.yield() catch {}) {
            const mask = lock();
            defer unlock(mask);
            // Let the spawns that a held back signal waits for finish first,
            // and start nothing once Roc is ending.
            if (anyHeldBack() or state.report != null) continue;
            claimSignals();
            self.next = state.first;
            state.first = self;
            state.spawning += 1;
            return;
        }
    }

    /// The spawn succeeded.
    pub fn started(self: *Child, id: std.process.Child.Id) void {
        self.closeReadEnd();
        const mask = lock();
        defer unlock(mask);
        self.id = id;
        finishSpawn();
    }

    /// The spawn failed, so there is no process to register.
    pub fn spawnFailed(self: *Child) void {
        const mask = lock();
        defer unlock(mask);
        // Still registered, so that a held back signal is treated as one for
        // this kind of child.
        finishSpawn();
        self.unlink();
        if (!wantsSignals()) unclaimSignals();
        self.reason.close();
        self.reason = .none;
    }

    /// Wait for the process to exit, then collect its status. The process is
    /// forgotten while it is still a zombie, so a signal is never sent to
    /// another process that was given the same ID. The process must not have
    /// been waited for already.
    pub fn wait(self: *Child, process: *std.process.Child, io: std.Io) std.process.Child.WaitError!std.process.Child.Term {
        waitUntilExited(process.id.?);
        {
            const mask = lock();
            defer unlock(mask);
            // A child that ended while Roc reports and ends was most likely
            // ended by the same signal: the thread waiting for it goes no
            // further, so the report shows what the thread was doing.
            if (comptime !is_windows) if (state.report != null) parkWhileEnding(mask);
            self.id = null;
        }
        return process.wait(io);
    }

    /// End the process if it is still running, along with the processes it
    /// started, telling a `--watch` compiler child that no signal asked for
    /// it. It still has to be waited for.
    pub fn terminate(self: *Child) void {
        const mask = lock();
        defer unlock(mask);
        if (comptime is_windows) {
            const id = self.id orelse return;
            _ = std.os.windows.ntdll.NtTerminateProcess(id, @fromBackingInt(@intCast(1)));
        } else {
            self.end(null);
        }
    }

    /// End the process and collect its status, unless `wait` already has.
    pub fn kill(self: *Child, process: *std.process.Child, io: std.Io) void {
        if (process.id == null) return;
        self.terminate();
        _ = self.wait(process, io) catch {};
    }

    /// Stop handling signals for this child. After the last child's release,
    /// they do to Roc what they did before.
    pub fn release(self: *Child) void {
        {
            const mask = lock();
            defer unlock(mask);
            self.unlink();
            if (!wantsSignals()) unclaimSignals();
        }
        // No handler writes to the pipe once the child is unlinked.
        self.reason.close();
        self.reason = .none;
    }

    /// Close this process's copy of the end the child inherited.
    fn closeReadEnd(self: *Child) void {
        if (comptime is_windows) return;
        if (self.reason.read == -1) return;
        _ = std.c.close(self.reason.read);
        self.reason.read = -1;
    }

    fn unlink(self: *Child) void {
        var link = &state.first;
        while (link.*) |child| : (link = &child.next) {
            if (child == self) {
                link.* = self.next;
                return;
            }
        }
    }

    fn send(self: *const Child, signal: posix.SIG) void {
        const id = self.id orelse return;
        posix.kill(id, signal) catch {};
    }

    /// End the child by its `endingSignal`, first telling a `--watch`
    /// compiler child the signal Roc received, or that it received none. A
    /// child Roc stopped is continued, so it gets to end.
    fn end(self: *const Child, received_signal: ?posix.SIG) void {
        if (comptime is_windows) unreachable; // Windows ends its children by `NtTerminateProcess`
        if (self.id == null) return;
        if (self.reason.write != -1) {
            const byte: u8 = if (received_signal) |signal| @intCast(@backingInt(signal)) else no_signal_byte;
            // The pipe is the child's own and holds at most this byte, so the
            // write fits.
            _ = std.c.write(self.reason.write, @ptrCast(&byte), 1);
        }
        self.send(self.endingSignal());
        if (self.kind == .compiler) self.send(.CONT);
    }

    /// The signal that is certain to end this child. Another `roc` process gets
    /// one it can handle, so that it ends its own children, unless it inherited
    /// ignoring that signal.
    fn endingSignal(self: *const Child) posix.SIG {
        return switch (self.kind) {
            .compiler => if (dispositionOf(.TERM) == posix.SIG.IGN) .KILL else .TERM,
            .app, .test_program, .repl_input => .KILL,
        };
    }
};

/// Record which signals Roc inherited as ignored, as `nohup` arranges. Call
/// this when Roc starts: LLVM's own handlers replace ignored signals too.
pub fn recordInherited() void {
    if (comptime is_windows) return;
    for (handled_signals, &state.inherited_ignored) |signal, *ignored| {
        ignored.* = dispositionOf(signal) == posix.SIG.IGN;
    }
}

/// Read why this process is ended from `fd`, the read end of the pipe its
/// watching `roc` opened (`ReasonPipe`).
pub fn setReasonSource(fd: posix.fd_t) void {
    if (comptime is_windows) return;
    // The handler reads it, where a read must never wait, and no process
    // this one starts inherits it.
    _ = std.c.fcntl(fd, std.c.F.SETFD, @as(c_int, std.c.FD_CLOEXEC));
    const flags = std.c.fcntl(fd, std.c.F.GETFL);
    const nonblock: u32 = @bitCast(std.c.O{ .NONBLOCK = true });
    if (flags == -1 or std.c.fcntl(fd, std.c.F.SETFL, flags | @as(c_int, @bitCast(nonblock))) == -1) return;
    reason_source.store(fd, .release);
}

/// The read end of the pipe that says why this process is ended, if its
/// watching `roc` gave one (`setReasonSource`).
var reason_source = std.atomic.Value(if (is_windows) c_int else posix.fd_t).init(-1);

/// The byte a watching `roc` writes to the reason pipe when it ends its child
/// without having received a signal. No signal is 0.
const no_signal_byte: u8 = 0;

/// What the watching `roc` wrote to the reason pipe: the signal it received,
/// `no_signal_byte`, or null when it wrote nothing, because the signal came
/// to this process directly. Called by a handler.
fn reasonGiven() ?u8 {
    const fd = reason_source.load(.acquire);
    if (fd == -1) return null;
    var byte: u8 = undefined;
    return if (std.c.read(fd, @ptrCast(&byte), 1) == 1) byte else null;
}

/// Whether a signal arrived while a child was registered.
pub fn received(signal: posix.SIG) bool {
    if (comptime is_windows) return false;
    const index = indexOf(signal) orelse return false;
    const mask = lock();
    defer unlock(mask);
    return state.received[index];
}

/// End Roc by a signal, so that its parent sees it ended that way.
pub fn endBySignal(signal: posix.SIG) noreturn {
    if (comptime is_windows) unreachable; // no process is ended by a signal there, so there is none to repeat
    posix.sigaction(signal, &.{
        .handler = .{ .handler = posix.SIG.DFL },
        .mask = posix.sigemptyset(),
        .flags = 0,
    }, null);
    var set = posix.sigemptyset();
    posix.sigaddset(&set, signal);
    // The handler runs with the signal blocked, and raising a blocked signal
    // only makes it pending.
    posix.sigprocmask(posix.SIG.UNBLOCK, &set, null);
    _ = std.c.raise(signal);
    // Only the first process of a container gets here: signals with their
    // default action do not end it.
    std.c._exit(128 + @as(c_int, @intCast(@backingInt(signal))));
}

/// Something that draws on the terminal the report is written to: the live
/// phase display (`progress.zig`). The report pauses it, so the two do not
/// write over each other.
pub const Display = struct {
    context: *anyopaque,
    /// Stop drawing and leave the cursor at the start of an empty line, until
    /// `resumeDrawing`. A report that ends Roc never resumes it.
    pause: *const fn (context: *anyopaque) void,
    resumeDrawing: *const fn (context: *anyopaque) void,
};

/// A command's time of building or running tests, during which a signal that
/// asks Roc to end first reports the work in progress. See `beginReporting`.
pub const ReportScope = struct {
    open: bool,

    /// End the scope. When a report is being printed, this waits for it to
    /// end Roc.
    pub fn end(self: ReportScope) void {
        if (!self.open) return;
        if (comptime is_windows) return windows_report.end();
        const mask = lock();
        if (state.report != null) parkWhileEnding(mask);
        defer unlock(mask);
        state.scopes -= 1;
        if (state.scopes == 0) unclaimInfoSignal();
        if (!wantsSignals()) unclaimSignals();
    }
};

/// Report the work in progress (`base.in_progress`) when Roc is asked to end,
/// until the scope's `end`. A command opens a scope for as long as it builds
/// or runs tests. The report is left out while a program Roc built runs for
/// the user, which decides what such a signal means, and when nothing is in
/// progress.
pub fn beginReporting() ReportScope {
    if (comptime !base.in_progress.enabled) return .{ .open = false };
    if (comptime is_windows) {
        windows_report.begin();
        return .{ .open = true };
    }
    if (!startReporter()) return .{ .open = false };
    const mask = lock();
    defer unlock(mask);
    claimSignals();
    state.scopes += 1;
    if (state.scopes == 1) claimInfoSignal();
    return .{ .open = true };
}

/// Pause `display` around reports, until `clearDisplay`.
pub fn setDisplay(display: Display) void {
    if (comptime !base.in_progress.enabled) return;
    const mask = lock();
    defer unlock(mask);
    state.display = display;
}

/// Stop pausing the display `setDisplay` set, before it goes away.
pub fn clearDisplay() void {
    if (comptime !base.in_progress.enabled) return;
    while (true) : (std.Thread.yield() catch {}) {
        const mask = lock();
        defer unlock(mask);
        if (state.display_in_use) continue;
        state.display = null;
        return;
    }
}

/// Write reports to `fd` instead of stderr. A `--watch` compiler child writes
/// its reports to the watching `roc`'s stderr: the watching `roc` captures the
/// child's own stderr, and has ended without reading it by the time the
/// report is written.
pub fn setReportDestination(fd: posix.fd_t) void {
    if (comptime is_windows) return;
    report_fd.store(fd, .release);
}

var report_fd = std.atomic.Value(if (is_windows) c_int else posix.fd_t).init(if (is_windows) 2 else posix.STDERR_FILENO);

/// The pipe the handler wakes the reporting thread through, one byte per
/// signal to report.
var wake_pipe: [2]if (is_windows) c_int else posix.fd_t = .{ -1, -1 };
/// Set while the reporting thread runs: from the first scope's beginning until
/// the process exits (`stopReporterAtExit`).
var reporter_started = std.atomic.Value(bool).init(false);
var reporter_mutex: std.atomic.Mutex = .unlocked;
var reporter_thread: ?std.Thread = null;
var stop_at_exit_registered = false;
/// The signal the report's heading names, which the handler stores before it
/// wakes the reporting thread to end Roc.
var heading_signal = std.atomic.Value(u8).init(0);

extern "c" fn atexit(function: *const fn () callconv(.c) void) c_int;

/// The byte that tells the reporting thread to return. No signal is 0.
const stop_reporter_byte: u8 = 0;

/// Start the reporting thread the first time a scope begins. Returns whether
/// it runs; without one (no pipe or thread could be made) no scope opens.
fn startReporter() bool {
    if (reporter_started.load(.acquire)) return true;
    while (!reporter_mutex.tryLock()) std.Thread.yield() catch {};
    defer reporter_mutex.unlock();
    if (reporter_started.load(.acquire)) return true;
    var fds: [2]posix.fd_t = undefined;
    if (std.c.pipe(&fds) != 0) return false;
    for (fds) |fd| _ = std.c.fcntl(fd, std.c.F.SETFD, @as(c_int, std.c.FD_CLOEXEC));
    // The handler writes while it holds the lock, so a write must never wait.
    const write_flags = std.c.fcntl(fds[1], std.c.F.GETFL);
    const nonblock: u32 = @bitCast(std.c.O{ .NONBLOCK = true });
    if (write_flags == -1 or std.c.fcntl(fds[1], std.c.F.SETFL, write_flags | @as(c_int, @bitCast(nonblock))) == -1) {
        _ = std.c.close(fds[0]);
        _ = std.c.close(fds[1]);
        return false;
    }
    // The process's exit ends the thread first, so what exit runs afterwards
    // (the C library's and LLVM's exit handlers) runs with one thread, as it
    // does without a report: with a second thread alive, every lock those
    // take is a real one.
    if (!stop_at_exit_registered) {
        if (atexit(&stopReporterAtExit) != 0) {
            _ = std.c.close(fds[0]);
            _ = std.c.close(fds[1]);
            return false;
        }
        stop_at_exit_registered = true;
    }
    wake_pipe = fds;
    reporter_thread = std.Thread.spawn(.{}, reporterMain, .{fds[0]}) catch {
        _ = std.c.close(fds[0]);
        _ = std.c.close(fds[1]);
        return false;
    };
    reporter_started.store(true, .release);
    return true;
}

/// End the reporting thread as the process exits. A report being printed
/// ends the process by its signal instead, so this waits for that.
fn stopReporterAtExit() callconv(.c) void {
    while (!reporter_mutex.tryLock()) std.Thread.yield() catch {};
    defer reporter_mutex.unlock();
    const thread = reporter_thread orelse return;
    {
        const mask = lock();
        if (state.report != null) parkWhileEnding(mask);
        defer unlock(mask);
        // A signal from here on ends Roc without a report.
        state.scopes = 0;
        unclaimInfoSignal();
        if (!wantsSignals()) unclaimSignals();
    }
    reporter_started.store(false, .release);
    // The handlers write no more wakes now, and the few a pipe can hold
    // unread leave room for this one.
    _ = std.c.write(wake_pipe[1], @ptrCast(&stop_reporter_byte), 1);
    thread.join();
    reporter_thread = null;
    _ = std.c.close(wake_pipe[0]);
    _ = std.c.close(wake_pipe[1]);
    wake_pipe = .{ -1, -1 };
}

/// Ask the reporting thread to report `signal`. Called by a handler.
fn wakeReporter(signal: posix.SIG) void {
    const byte: u8 = @intCast(@backingInt(signal));
    // The write end does not block: a full pipe already holds a wake the
    // thread has yet to take, so a write that finds it full can be dropped.
    _ = std.c.write(wake_pipe[1], @ptrCast(&byte), 1);
}

/// Release the lock and wait for the reporting thread to end Roc.
fn parkWhileEnding(mask: Mask) noreturn {
    unlock(mask);
    while (true) _ = pause();
}

extern "c" fn pause() c_int;

fn reporterMain(wake_fd: posix.fd_t) void {
    while (true) {
        var byte: u8 = undefined;
        const read = std.c.read(wake_fd, @ptrCast(&byte), 1);
        if (read != 1) {
            if (posix.errno(read) == .INTR) continue;
            return;
        }
        if (byte == stop_reporter_byte) return;
        const signal: posix.SIG = @fromBackingInt(@as(@typeInfo(posix.SIG).@"enum".tag_type, byte));
        const ending = signal != info_signal;
        var heading_buf: [96]u8 = undefined;
        const named: posix.SIG = @fromBackingInt(@as(@typeInfo(posix.SIG).@"enum".tag_type, heading_signal.load(.acquire)));
        const heading = if (ending)
            std.fmt.bufPrint(&heading_buf, "roc received SIG{s} while running this, longest-running first:", .{@tagName(named)}) catch unreachable // every signal name fits
        else
            "roc is running this, longest-running first:";
        const text = formatReport(heading);
        defer if (text) |bytes| std.heap.page_allocator.free(bytes);
        if (text) |bytes| {
            const display = takeDisplay();
            if (display) |d| d.pause(d.context);
            writeAllTo(report_fd.load(.acquire), bytes);
            if (!ending) if (display) |d| {
                d.resumeDrawing(d.context);
                releaseDisplay();
            };
        }
        if (ending) {
            _ = lock();
            endChildrenAndRoc(signal);
        }
    }
}

/// The report of what is in progress, under `heading`, or null when nothing
/// is (or there is no memory to write it in).
fn formatReport(heading: []const u8) ?[]u8 {
    const allocator = std.heap.page_allocator;
    const entries = base.in_progress.snapshot(allocator) catch return null;
    defer allocator.free(entries);
    if (entries.len == 0) return null;
    const now = base.in_progress.nowNs();

    var cwd_buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd: ?[]const u8 = if (std.process.currentPath(std.Options.debug_io, &cwd_buf)) |len| cwd_buf[0..len] else |_| null;
    var text: std.Io.Writer.Allocating = .init(allocator);
    errdefer text.deinit();
    // On a line of its own, after whatever the terminal echoed.
    text.writer.writeByte('\n') catch return null;
    base.in_progress.writeReport(&text.writer, heading, entries, now, cwd) catch return null;
    text.writer.writeByte('\n') catch return null;
    return text.toOwnedSlice() catch null;
}

fn takeDisplay() ?Display {
    const mask = lock();
    defer unlock(mask);
    const display = state.display orelse return null;
    state.display_in_use = true;
    return display;
}

fn releaseDisplay() void {
    const mask = lock();
    defer unlock(mask);
    state.display_in_use = false;
}

fn writeAllTo(fd: posix.fd_t, bytes: []const u8) void {
    var rest = bytes;
    while (rest.len != 0) {
        const written = std.c.write(fd, rest.ptr, rest.len);
        if (written < 0) {
            if (posix.errno(written) == .INTR) continue;
            return;
        }
        rest = rest[@intCast(written)..];
    }
}

fn claimInfoSignal() void {
    const signal = info_signal orelse return;
    state.owner = std.c.getpid();
    if (dispositionOf(signal) == posix.SIG.IGN) return;
    var previous: posix.Sigaction = undefined;
    posix.sigaction(signal, &.{
        .handler = .{ .sigaction = &handleInfoSignal },
        .mask = posix.sigemptyset(),
        .flags = posix.SA.RESTART | posix.SA.SIGINFO,
    }, &previous);
    state.replaced_info = previous;
}

fn unclaimInfoSignal() void {
    const signal = info_signal orelse return;
    if (state.replaced_info) |*previous| posix.sigaction(signal, previous, null);
    state.replaced_info = null;
}

/// Windows reports from a console control handler, which the system runs on
/// a thread of its own when Ctrl+C or Ctrl+Break is typed or the console is
/// closed. The handler prints the report and declines the event, so the next
/// handler, in the end the system's default one, ends Roc as it would have
/// without the report. Processes Roc started in the same console get the
/// event themselves.
const windows_report = struct {
    const win = std.os.windows;
    const HandlerRoutine = *const fn (ctrl_type: win.DWORD) callconv(.winapi) win.BOOL;

    extern "kernel32" fn SetConsoleCtrlHandler(handler: ?HandlerRoutine, add: win.BOOL) callconv(.winapi) win.BOOL;
    extern "kernel32" fn GetStdHandle(std_handle: win.DWORD) callconv(.winapi) ?win.HANDLE;
    extern "kernel32" fn WriteFile(file: win.HANDLE, buffer: [*]const u8, count: win.DWORD, written: ?*win.DWORD, overlapped: ?*anyopaque) callconv(.winapi) win.BOOL;

    const ctrl_c_event: win.DWORD = 0;
    const ctrl_break_event: win.DWORD = 1;
    const ctrl_close_event: win.DWORD = 2;
    const std_error_handle: win.DWORD = @bitCast(@as(i32, -12));

    /// Whether a report was printed, so a second event prints none.
    var reported = false;

    fn begin() void {
        const mask = lock();
        defer unlock(mask);
        if (state.scopes == 0) _ = SetConsoleCtrlHandler(&handle, .TRUE);
        state.scopes += 1;
    }

    fn end() void {
        const mask = lock();
        defer unlock(mask);
        state.scopes -= 1;
        if (state.scopes == 0) _ = SetConsoleCtrlHandler(&handle, .FALSE);
    }

    fn handle(ctrl_type: win.DWORD) callconv(.winapi) win.BOOL {
        const heading = if (ctrl_type == ctrl_c_event)
            "roc was interrupted by Ctrl+C while running this, longest-running first:"
        else if (ctrl_type == ctrl_break_event)
            "roc was interrupted by Ctrl+Break while running this, longest-running first:"
        else if (ctrl_type == ctrl_close_event)
            "roc's console was closed while it was running this, longest-running first:"
        else
            return .FALSE;
        {
            const mask = lock();
            defer unlock(mask);
            if (state.scopes == 0 or reported or builtProgramRunning()) return .FALSE;
            reported = true;
        }
        const text = formatReport(heading) orelse return .FALSE;
        defer std.heap.page_allocator.free(text);
        const display = takeDisplay();
        if (display) |d| d.pause(d.context);
        const stderr = GetStdHandle(std_error_handle) orelse return .FALSE;
        var rest = text;
        while (rest.len != 0) {
            var written: win.DWORD = 0;
            const chunk: win.DWORD = @intCast(@min(rest.len, std.math.maxInt(win.DWORD)));
            if (WriteFile(stderr, rest.ptr, chunk, &written, null) == .FALSE or written == 0) break;
            rest = rest[written..];
        }
        return .FALSE;
    }
};

const State = struct {
    first: ?*Child = null,
    /// How many registered children have a spawn in progress.
    spawning: usize = 0,
    /// Signals that arrived during a spawn, to act on once it finishes.
    held_back: [handled_signals.len]bool = @splat(false),
    received: [handled_signals.len]bool = @splat(false),
    /// The signals that were already ignored when Roc started.
    inherited_ignored: [handled_signals.len]bool = @splat(false),
    /// What each signal did before children were registered, unless unchanged.
    replaced: [handled_signals.len]?posix.Sigaction = @splat(null),
    /// What `info_signal` did before the first report scope began, unless
    /// unchanged.
    replaced_info: ?posix.Sigaction = null,
    /// The process the registry belongs to.
    owner: if (is_windows) void else posix.pid_t = if (is_windows) {} else 0,
    /// How many report scopes are open (`beginReporting`).
    scopes: usize = 0,
    /// The signal Roc is reporting and then ending by, once one arrived in a
    /// report scope.
    report: ?posix.SIG = null,
    /// What draws on the terminal the report is written to, if anything.
    display: ?Display = null,
    /// Whether the reporting thread is between a display's `pause` and
    /// `resumeDrawing`.
    display_in_use: bool = false,
};

var state: State = .{};
var locked = std.atomic.Value(bool).init(false);

fn indexOf(signal: posix.SIG) ?usize {
    return std.mem.findScalar(posix.SIG, &handled_signals, signal);
}

fn acquire() void {
    while (locked.swap(true, .acquire)) std.atomic.spinLoopHint();
}

const Mask = if (is_windows) void else posix.sigset_t;

fn lock() Mask {
    if (comptime is_windows) return acquire();
    var set = posix.sigemptyset();
    for (handled_signals) |signal| posix.sigaddset(&set, signal);
    if (info_signal) |signal| posix.sigaddset(&set, signal);
    var previous: posix.sigset_t = undefined;
    posix.sigprocmask(posix.SIG.BLOCK, &set, &previous);
    acquire();
    return previous;
}

fn unlock(previous: Mask) void {
    locked.store(false, .release);
    if (comptime is_windows) return;
    posix.sigprocmask(posix.SIG.SETMASK, &previous, null);
}

/// Whether the signals must be handled: a child is registered, or a report
/// scope is open.
fn wantsSignals() bool {
    return state.first != null or state.scopes > 0;
}

/// Whether a program Roc built runs for the user now.
fn builtProgramRunning() bool {
    var next = state.first;
    while (next) |child| : (next = child.next) {
        if (child.kind.isBuiltProgram()) return true;
    }
    return false;
}

fn anyHeldBack() bool {
    return std.mem.findScalar(bool, &state.held_back, true) != null;
}

fn finishSpawn() void {
    state.spawning -= 1;
    if (comptime is_windows) return;
    if (state.spawning > 0) return;
    for (handled_signals, &state.held_back) |signal, *held_back| {
        if (!held_back.*) continue;
        held_back.* = false;
        // Pass it on even if the terminal sent it: the child may not have
        // existed yet when the terminal did.
        act(signal, .only_roc);
    }
}

fn dispositionOf(signal: posix.SIG) ?posix.Sigaction.handler_fn {
    var current: posix.Sigaction = undefined;
    posix.sigaction(signal, null, &current);
    return current.handler.handler;
}

/// Handle the signals, except one that is ignored now or was when Roc started
/// (e.g. by `nohup`), which is ignored in Roc and in its children. Starting a
/// program resets a handled signal to its default action.
///
/// Called whenever a child is registered or a report scope begins, so that a
/// signal another handler took over since (the REPL's handler for an
/// effectful input, say) is claimed again.
///
/// LLVM may have installed handlers of its own, before or while a report
/// scope is open, which delete the files it has not finished writing. Its
/// handler puts back the one it replaced, if that was this one, and raises
/// the signal again, so the report still follows. Roc never runs LLVM while a
/// child is registered.
fn claimSignals() void {
    if (comptime is_windows) return;
    state.owner = std.c.getpid();
    for (handled_signals, state.inherited_ignored, &state.replaced) |signal, inherited_ignored, *replaced| {
        const current = dispositionOf(signal);
        if (replaced.* != null and current == installedHandler(inherited_ignored)) continue;
        replaced.* = null;
        if (current == posix.SIG.IGN) continue;
        const action: posix.Sigaction = if (inherited_ignored) .{
            .handler = .{ .handler = posix.SIG.IGN },
            .mask = posix.sigemptyset(),
            .flags = 0,
        } else .{
            .handler = .{ .sigaction = &handleSignal },
            .mask = posix.sigemptyset(),
            .flags = posix.SA.RESTART | posix.SA.SIGINFO,
        };
        var previous: posix.Sigaction = undefined;
        posix.sigaction(signal, &action, &previous);
        replaced.* = previous;
    }
}

/// Put back what each claimed signal did before, unless another handler
/// took it over since, which then stays.
fn unclaimSignals() void {
    if (comptime is_windows) return;
    for (handled_signals, state.inherited_ignored, &state.replaced) |signal, inherited_ignored, *replaced| {
        if (replaced.*) |*previous| {
            if (dispositionOf(signal) == installedHandler(inherited_ignored)) posix.sigaction(signal, previous, null);
        }
        replaced.* = null;
    }
}

/// The disposition `claimSignals` installs for a signal.
fn installedHandler(inherited_ignored: bool) ?posix.Sigaction.handler_fn {
    if (inherited_ignored) return posix.SIG.IGN;
    return @ptrCast(&handleSignal);
}

const Recipient = enum { only_roc, process_group };

extern "c" fn getsid(pid: std.c.pid_t) std.c.pid_t;
extern "c" fn getpgrp() std.c.pid_t;
extern "c" fn tcgetpgrp(fd: c_int) std.c.pid_t;

/// Who a signal that Roc received was sent to.
///
/// A terminal sends the signals typed on it to its whole foreground process
/// group, which includes the children. But when the terminal goes away, SIGHUP
/// goes to the leader of its session alone, and to the process group only once
/// the leader has ended.
fn recipientOf(signal: posix.SIG, info: *const posix.siginfo_t) Recipient {
    if (signal == .HUP and getsid(0) == std.c.getpid()) return .only_roc;
    if (comptime builtin.os.tag.isDarwin()) {
        // Darwin reports a typed signal as sent by the program that displays
        // the terminal, exactly as if that program had called `kill`. So these
        // two count as typed whenever they could have been. One that another
        // process sends to Roc alone, while Roc is in the foreground of a
        // terminal, is therefore not passed on.
        const can_be_typed = signal == .INT or signal == .QUIT;
        return if (can_be_typed and inForeground()) .process_group else .only_roc;
    }
    // Elsewhere, the kernel itself is the sender of what a terminal sends.
    const from_kernel = if (comptime builtin.os.tag == .freebsd)
        info.pid == 0
    else if (comptime builtin.os.tag == .netbsd)
        info.info.code > 0
    else
        info.code > 0;
    return if (from_kernel) .process_group else .only_roc;
}

/// Whether Roc is in the foreground process group of its terminal, if any.
fn inForeground() bool {
    const terminal = std.c.open("/dev/tty", .{ .ACCMODE = .RDONLY, .NOCTTY = true, .NONBLOCK = true, .CLOEXEC = true });
    if (terminal == -1) return false;
    defer _ = std.c.close(terminal);
    return tcgetpgrp(terminal) == getpgrp();
}

fn handleInfoSignal(_: posix.SIG, _: *const posix.siginfo_t, _: ?*anyopaque) callconv(.c) void {
    // A child between fork and exec has no report to print.
    if (std.c.getpid() != state.owner) return;

    const errno = std.c._errno().*;
    defer std.c._errno().* = errno;

    const mask = lock();
    defer unlock(mask);
    if (state.scopes == 0 or state.report != null or builtProgramRunning()) return;
    wakeReporter(info_signal.?);
}

fn handleSignal(signal: posix.SIG, info: *const posix.siginfo_t, _: ?*anyopaque) callconv(.c) void {
    // Between fork and exec, a child runs this handler with a copy of the
    // registry that no thread will ever unlock.
    if (std.c.getpid() != state.owner) endBySignal(signal);

    const errno = std.c._errno().*;
    defer std.c._errno().* = errno;

    // Block the other handled signals too, so that none interrupts the lock.
    const mask = lock();
    defer unlock(mask);
    if (state.spawning > 0) {
        state.held_back[indexOf(signal).?] = true;
        return;
    }
    act(signal, recipientOf(signal, info));
}

/// Do what a signal asks for. Requires the lock. When that ends Roc, the lock
/// stays held, so no other thread gets to report how its child ended.
fn act(signal: posix.SIG, recipient: Recipient) void {
    state.received[indexOf(signal).?] = true;
    // The reporting thread ends Roc once it has printed the report.
    if (state.report != null) return;

    var child_decides = false;
    var next = state.first;
    while (next) |child| : (next = child.next) {
        if (!child.kind.decidesItself(signal)) continue;
        child_decides = true;
        if (recipient == .only_roc) child.send(signal);
    }
    if (child_decides) return;

    if (state.scopes > 0 and !builtProgramRunning()) {
        // A `--watch` compiler child names the signal its watching `roc`
        // received, and reports nothing when that received none.
        const reason = reasonGiven();
        if (reason) |byte| if (byte == no_signal_byte) endChildrenAndRoc(signal);
        heading_signal.store(reason orelse @intCast(@backingInt(signal)), .release);
        state.report = signal;
        wakeReporter(signal);
        return;
    }
    endChildrenAndRoc(signal);
}

/// End every registered child, then Roc. Requires the lock, which stays
/// held, so no other thread gets to report how its child ended.
///
/// Roc ends only once its `roc` children have: a `--watch` child may still
/// be printing its report, which then comes before whatever Roc's parent
/// prints once Roc has ended.
fn endChildrenAndRoc(signal: posix.SIG) noreturn {
    var next = state.first;
    while (next) |child| : (next = child.next) child.end(signal);
    next = state.first;
    while (next) |child| : (next = child.next) {
        if (child.kind != .compiler) continue;
        if (child.id) |id| waitUntilExited(id);
    }
    endBySignal(signal);
}

/// Block until a child process has exited, leaving it to be waited for.
fn waitUntilExited(id: std.process.Child.Id) void {
    if (comptime is_windows) {
        _ = std.os.windows.ntdll.NtWaitForSingleObject(id, .FALSE, null);
    } else if (comptime builtin.os.tag == .linux) {
        const linux = std.os.linux; // the libc declaration differs between libcs
        var info: linux.siginfo_t = undefined;
        while (linux.errno(linux.waitid(.PID, id, &info, linux.W.EXITED | linux.W.NOWAIT, null)) == .INTR) {}
    } else {
        const libc = struct {
            extern "c" fn waitid(id_type: c_int, id: c_uint, info: *posix.siginfo_t, options: c_int) c_int;
        };
        // From each system's `sys/wait.h`: the standard library declares only
        // some of these.
        const p_pid: c_int, const w_exited: c_int, const w_nowait: c_int = if (comptime builtin.os.tag.isDarwin())
            .{ 1, 0x04, 0x20 }
        else if (comptime builtin.os.tag == .freebsd)
            .{ 0, posix.W.EXITED, posix.W.NOWAIT }
        else if (comptime builtin.os.tag == .openbsd)
            .{ 2, 0x04, 0x10 }
        else if (comptime builtin.os.tag == .netbsd)
            .{ 1, 0x20, 0x10000 }
        else
            @compileError("waiting for a child process is not implemented for this OS");
        var info: posix.siginfo_t = undefined;
        while (posix.errno(libc.waitid(p_pid, @intCast(id), &info, w_exited | w_nowait)) == .INTR) {}
    }
}

fn spawnForTest(child: *Child, argv: []const []const u8) std.process.SpawnError!std.process.Child {
    child.beginSpawn();
    const process = std.process.spawn(std.testing.io, .{ .argv = argv }) catch |err| {
        child.spawnFailed();
        return err;
    };
    child.started(process.id.?);
    return process;
}

test "a signal that only Roc receives is passed on to the app" {
    if (comptime is_windows) return error.SkipZigTest;

    var app: Child = .{ .kind = .app };
    var process = try spawnForTest(&app, &.{ "sleep", "60" });
    defer app.release();
    try posix.kill(std.c.getpid(), .TERM);

    const term = try app.wait(&process, std.testing.io);
    try std.testing.expectEqual(std.process.Child.Term{ .signal = .TERM }, term);
    try std.testing.expect(received(.TERM));
    try std.testing.expect(!received(.HUP));
}

test "signals do what they did before once no child is registered" {
    if (comptime is_windows) return error.SkipZigTest;

    // Building with LLVM leaves handlers like this one behind.
    const other = struct {
        fn handle(_: posix.SIG) callconv(.c) void {}
    };
    var original: posix.Sigaction = undefined;
    posix.sigaction(.HUP, &.{ .handler = .{ .handler = &other.handle }, .mask = posix.sigemptyset(), .flags = 0 }, &original);
    defer posix.sigaction(.HUP, &original, null);

    var app: Child = .{ .kind = .app };
    var process = try spawnForTest(&app, &.{"true"});
    try std.testing.expect(dispositionOf(.TERM) != posix.SIG.DFL);
    try std.testing.expect(dispositionOf(.HUP) != &other.handle);
    _ = try app.wait(&process, std.testing.io);
    app.release();
    try std.testing.expectEqual(posix.SIG.DFL, dispositionOf(.TERM));
    try std.testing.expect(dispositionOf(.HUP) == &other.handle);

    var missing: Child = .{ .kind = .compiler };
    try std.testing.expectError(error.FileNotFound, spawnForTest(&missing, &.{"/nonexistent/program"}));
    try std.testing.expectEqual(posix.SIG.DFL, dispositionOf(.TERM));
}

test "a signal inherited as ignored is ignored while a child runs, whatever replaced it since" {
    if (comptime is_windows) return error.SkipZigTest;

    const ignore: posix.Sigaction = .{ .handler = .{ .handler = posix.SIG.IGN }, .mask = posix.sigemptyset(), .flags = 0 };
    const default: posix.Sigaction = .{ .handler = .{ .handler = posix.SIG.DFL }, .mask = posix.sigemptyset(), .flags = 0 };
    var original: posix.Sigaction = undefined;
    posix.sigaction(.HUP, &ignore, &original);
    defer {
        posix.sigaction(.HUP, &original, null);
        recordInherited();
    }
    recordInherited();
    posix.sigaction(.HUP, &default, null);

    var app: Child = .{ .kind = .app };
    var process = try spawnForTest(&app, &.{"true"});
    try std.testing.expect(dispositionOf(.HUP) == posix.SIG.IGN);
    _ = try app.wait(&process, std.testing.io);
    app.release();
    try std.testing.expect(dispositionOf(.HUP) == posix.SIG.DFL);
}

test "reporting claims the ending signals while it is open, whether or not a child runs" {
    if (comptime is_windows) return error.SkipZigTest;

    const reporting = beginReporting();
    try std.testing.expect(reporting.open);
    try std.testing.expect(dispositionOf(.TERM) != posix.SIG.DFL);
    try std.testing.expect(dispositionOf(.INT) != posix.SIG.DFL);

    var compiler: Child = .{ .kind = .compiler };
    var process = try spawnForTest(&compiler, &.{"true"});
    _ = try compiler.wait(&process, std.testing.io);
    compiler.release();
    try std.testing.expect(dispositionOf(.TERM) != posix.SIG.DFL);

    reporting.end();
    try std.testing.expectEqual(posix.SIG.DFL, dispositionOf(.TERM));
    try std.testing.expectEqual(posix.SIG.DFL, dispositionOf(.INT));
}

test "terminating a child ends it" {
    if (comptime is_windows) return error.SkipZigTest;

    for ([_]Kind{ .compiler, .test_program }, [_]posix.SIG{ .TERM, .KILL }) |kind, signal| {
        var child: Child = .{ .kind = kind };
        var process = try spawnForTest(&child, &.{ "sleep", "60" });
        defer child.release();
        child.terminate();
        const term = try child.wait(&process, std.testing.io);
        try std.testing.expectEqual(std.process.Child.Term{ .signal = signal }, term);
    }
}

const Terminal = struct {
    extern "c" fn posix_openpt(flags: c_int) c_int;
    extern "c" fn grantpt(fd: c_int) c_int;
    extern "c" fn unlockpt(fd: c_int) c_int;
    extern "c" fn ptsname(fd: c_int) ?[*:0]const u8;

    /// `TIOCSCTTY`, whose Darwin value the standard library does not declare.
    const take_controlling_terminal = if (builtin.os.tag.isDarwin()) 0x20007461 else posix.T.IOCSCTTY;

    const exit_process_group = 10;
    const exit_only_roc = 11;

    fn reportRecipient(signal: posix.SIG, info: *const posix.siginfo_t, _: ?*anyopaque) callconv(.c) void {
        std.c._exit(switch (recipientOf(signal, info)) {
            .process_group => exit_process_group,
            .only_roc => exit_only_roc,
        });
    }

    /// Runs in a forked process: start a session, optionally take over the
    /// terminal, say so on it, and exit with who the first signal was sent to.
    fn waitForSignal(path: [*:0]const u8, take_over: bool) noreturn {
        if (std.c.setsid() == -1) std.c._exit(1);
        const fd = std.c.open(path, .{ .ACCMODE = .RDWR, .NOCTTY = true });
        if (fd == -1) std.c._exit(2);
        if (take_over and std.c.ioctl(fd, take_controlling_terminal, @as(c_int, 0)) == -1) std.c._exit(3);
        for ([_]posix.SIG{ .INT, .HUP }) |signal| posix.sigaction(signal, &.{
            .handler = .{ .sigaction = &reportRecipient },
            .mask = posix.sigemptyset(),
            .flags = posix.SA.SIGINFO,
        }, null);
        if (std.c.write(fd, "r", 1) != 1) std.c._exit(4);
        // Never outlive a test that failed to signal this process.
        _ = std.c.alarm(30);
        while (true) _ = pause();
    }
};

test "a signal is passed on only when the terminal did not send it to the children too" {
    if (comptime is_windows) return error.SkipZigTest;

    const Source = enum { typed_interrupt, sent_interrupt, sent_interrupt_without_terminal, closed_terminal };
    for (std.enums.values(Source)) |source| {
        const master = Terminal.posix_openpt(@bitCast(posix.O{ .ACCMODE = .RDWR, .NOCTTY = true, .CLOEXEC = true }));
        try std.testing.expect(master != -1);
        var master_open = true;
        defer if (master_open) {
            _ = std.c.close(master);
        };
        try std.testing.expectEqual(0, Terminal.grantpt(master));
        try std.testing.expectEqual(0, Terminal.unlockpt(master));
        const path = Terminal.ptsname(master).?;

        const pid = std.c.fork();
        try std.testing.expect(pid != -1);
        if (pid == 0) {
            _ = std.c.close(master);
            Terminal.waitForSignal(path, source != .sent_interrupt_without_terminal);
        }

        var ready: [1]u8 = undefined;
        try std.testing.expectEqual(1, std.c.read(master, &ready, 1));
        switch (source) {
            .typed_interrupt => try std.testing.expectEqual(1, std.c.write(master, "\x03", 1)),
            .sent_interrupt, .sent_interrupt_without_terminal => try posix.kill(pid, .INT),
            .closed_terminal => {
                _ = std.c.close(master);
                master_open = false;
            },
        }

        // Read what the terminal echoes, as a program that displays one does,
        // until the process has closed it: Darwin does not let the process that
        // controls a terminal exit while there is output left to read.
        var output: [64]u8 = undefined;
        while (master_open and std.c.read(master, &output, output.len) > 0) {}

        var status: c_int = undefined;
        try std.testing.expectEqual(pid, std.c.waitpid(pid, &status, 0));
        const expected: u8 = switch (source) {
            .typed_interrupt => Terminal.exit_process_group,
            // Darwin does not tell this one from a typed interrupt.
            .sent_interrupt => if (comptime builtin.os.tag.isDarwin()) Terminal.exit_process_group else Terminal.exit_only_roc,
            .sent_interrupt_without_terminal, .closed_terminal => Terminal.exit_only_roc,
        };
        try std.testing.expect(posix.W.IFEXITED(@bitCast(status)));
        try std.testing.expectEqual(expected, posix.W.EXITSTATUS(@bitCast(status)));
    }
}
