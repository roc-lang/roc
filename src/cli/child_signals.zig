//! Ends the processes Roc starts when Roc itself is told to end.
//!
//! A signal sent to Roc's process ID reaches only Roc, so every child process
//! is registered here for as long as it runs. A signal that asks Roc to end is
//! then handled on behalf of the registered children: see `Kind`.
//!
//! The registry is a list guarded by a spin lock, because the signal handler
//! reads it. A thread that takes the lock blocks the handled signals first, so
//! the handler never waits for the thread it interrupted.
//!
//! Windows has none of these signals, so there the registry only serves to end
//! the children that Roc itself wants ended.

const std = @import("std");
const builtin = @import("builtin");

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
};

/// The signals that ask a process to end and that a process can handle.
const handled_signals = if (is_windows) [_]posix.SIG{} else [_]posix.SIG{ .INT, .TERM, .HUP, .QUIT };

/// A child process, registered from the start of its spawn until `release`.
/// The registry points to it, so it must not move in between.
pub const Child = struct {
    kind: Kind,
    /// Null until the process has started, and again once it has exited.
    id: ?std.process.Child.Id = null,
    next: ?*Child = null,

    /// Register the child just before spawning its process. Exactly one of
    /// `started` and `spawnFailed` must follow the spawn: signals that arrive in
    /// between are held back until then.
    pub fn beginSpawn(self: *Child) void {
        while (true) : (std.Thread.yield() catch {}) {
            const mask = lock();
            defer unlock(mask);
            // Let the spawns that a held back signal waits for finish first.
            if (anyHeldBack()) continue;
            if (state.first == null) claimSignals();
            self.next = state.first;
            state.first = self;
            state.spawning += 1;
            return;
        }
    }

    /// The spawn succeeded.
    pub fn started(self: *Child, id: std.process.Child.Id) void {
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
        if (state.first == null) unclaimSignals();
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
            self.id = null;
        }
        return process.wait(io);
    }

    /// End the process if it is still running, along with the processes it
    /// started. It still has to be waited for.
    pub fn terminate(self: *Child) void {
        const mask = lock();
        defer unlock(mask);
        if (comptime is_windows) {
            const id = self.id orelse return;
            _ = std.os.windows.ntdll.NtTerminateProcess(id, @fromBackingInt(@intCast(1)));
        } else {
            self.send(self.endingSignal());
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
        const mask = lock();
        defer unlock(mask);
        self.unlink();
        if (state.first == null) unclaimSignals();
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
    /// The process the registry belongs to.
    owner: if (is_windows) void else posix.pid_t = if (is_windows) {} else 0,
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
/// LLVM may have installed handlers of its own, which delete the files it has
/// not finished writing. Roc never runs LLVM while a child is registered, so
/// there are none to delete.
fn claimSignals() void {
    if (comptime is_windows) return;
    state.owner = std.c.getpid();
    for (handled_signals, state.inherited_ignored, &state.replaced) |signal, inherited_ignored, *replaced| {
        if (dispositionOf(signal) == posix.SIG.IGN) continue;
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

fn unclaimSignals() void {
    if (comptime is_windows) return;
    for (handled_signals, &state.replaced) |signal, *replaced| {
        if (replaced.*) |*previous| posix.sigaction(signal, previous, null);
        replaced.* = null;
    }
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

    var child_decides = false;
    var next = state.first;
    while (next) |child| : (next = child.next) {
        if (!child.kind.decidesItself(signal)) continue;
        child_decides = true;
        if (recipient == .only_roc) child.send(signal);
    }
    if (child_decides) return;

    next = state.first;
    while (next) |child| : (next = child.next) child.send(child.endingSignal());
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
    extern "c" fn pause() c_int;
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
