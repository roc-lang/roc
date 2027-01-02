//! Runs entrypoints of a published program image in isolated-effects
//! processes (design.md "Isolated Effects") and collects what each observed.
//!
//! Each entrypoint runs in a process of its own, started from the platform's
//! isolated-effects host executable. Up to `slot_count` run at once, each
//! bound to one slot of the shared control block by the coordination file
//! beside its copy of the executable.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const ipc = @import("ipc");
const child_signals = @import("child_signals.zig");

const Allocator = std.mem.Allocator;
const isolated = ipc.isolated;

/// One observation the Roc code reported while its entrypoint ran.
pub const Event = struct {
    kind: Kind,
    payload: []u8,

    pub const Kind = enum { dbg, expect_failed };
};

/// How an entrypoint's process ended, as far as its result goes.
pub const Verdict = union(enum) {
    /// The entrypoint returned this `Bool` and the process exited cleanly.
    returned: bool,
    /// The Roc code crashed, or the process did not complete the entrypoint;
    /// the message says which.
    crashed: []u8,
    /// A `?` in the expect evaluated an `Err`. The message renders the
    /// `Err`; the region is the `?` expression's source byte range.
    expect_err: struct {
        message: []u8,
        region_start: u32,
        region_end: u32,
    },
    /// The Roc code reached code that checking rejected and already
    /// reported.
    checked_error,
};

/// Everything one entrypoint's process observed. Owned by the allocator the
/// session ran with.
pub const Outcome = struct {
    verdict: Verdict,
    events: []Event,
    /// Whether the slot ran out of room and dropped events.
    events_truncated: bool,
    /// How often each `expect` site of the program ran, indexed by site.
    /// Empty when the process could not be run.
    expect_counts: []isolated.ExpectCounts,
    /// What the process wrote to its standard output and error.
    stdout: []u8,
    stderr: []u8,

    pub fn deinit(self: *Outcome, gpa: Allocator) void {
        switch (self.verdict) {
            .returned => {},
            .crashed => |message| gpa.free(message),
            .expect_err => |failure| gpa.free(failure.message),
            .checked_error => {},
        }
        for (self.events) |event| gpa.free(event.payload);
        gpa.free(self.events);
        gpa.free(self.expect_counts);
        gpa.free(self.stdout);
        gpa.free(self.stderr);
        self.* = undefined;
    }
};

/// The published image and control block the processes map.
pub const Shared = struct {
    /// The shared-memory handle as the integer a coordination file carries.
    handle: usize,
    /// Start of the parent's mapping.
    base: [*]align(1) u8,
    /// Bytes of the mapping the child maps: everything published.
    size: usize,
    page_size: usize,
    control_offset: usize,
};

/// Everything that can go wrong while giving each slot its executable and
/// coordination file.
pub const PrepareError = Allocator.Error || std.Io.Dir.CopyFileError || std.Io.Dir.HardLinkError || std.Io.Dir.CreateDirPathError ||
    std.Io.File.OpenError || std.Io.File.Writer.Error;

/// Where a process's standard streams go.
pub const Stdio = enum {
    /// Standard input is empty, and standard output and error are collected
    /// into the outcome.
    captured,
    /// The process shares the streams of the command that started it. The
    /// outcome's output is empty.
    inherited,
    /// Like `inherited`, for an input to an interactive REPL: an interrupt
    /// ends the process and not the REPL.
    interactive,
};

/// A set of slots, each with its own path to the host executable.
pub const Session = struct {
    gpa: Allocator,
    io: std.Io,
    control: *isolated.Control,
    /// Each slot's executable path.
    exe_paths: [][]u8,

    /// Give every slot of the control block at `shared.control_offset` its
    /// own directory under `scratch_dir`, holding `exe_path` under its own
    /// name and named by a coordination file. A process locates its
    /// coordination file from its own executable's directory, which is why
    /// each slot needs its own path to the executable. `exe_path` must be on
    /// the same filesystem as `scratch_dir`.
    pub fn prepare(
        gpa: Allocator,
        io: std.Io,
        shared: Shared,
        exe_path: []const u8,
        scratch_dir: []const u8,
    ) PrepareError!Session {
        const control = isolated.controlAt(shared.base[0..shared.size], shared.control_offset) orelse
            unreachable; // the caller published this control block at this offset itself
        const exe_paths = try gpa.alloc([]u8, control.slot_count);
        var prepared: usize = 0;
        errdefer {
            for (exe_paths[0..prepared]) |path| gpa.free(path);
            gpa.free(exe_paths);
        }
        const exe_name = std.fs.path.basename(exe_path);
        const cwd = std.Io.Dir.cwd();
        for (exe_paths, 0..) |*slot_exe, slot| {
            const slot_dir = try std.fmt.allocPrint(gpa, "{s}{c}isolated-{d}", .{ scratch_dir, std.fs.path.sep, slot });
            defer gpa.free(slot_dir);
            try cwd.createDirPath(io, slot_dir);
            const path = try std.fs.path.join(gpa, &.{ slot_dir, exe_name });
            errdefer gpa.free(path);
            // Every slot runs the same file, but a process must find its own
            // slot's path when it asks for its executable's. Linux answers
            // with the path the process was started from, so a link is
            // enough there. Other systems may answer with any name of a
            // file that has several, so each slot gets a copy.
            if (builtin.os.tag == .linux) {
                try cwd.hardLink(exe_path, cwd, path, io, .{});
            } else {
                try cwd.copyFile(exe_path, cwd, path, io, .{ .permissions = .executable_file });
            }

            const coordination_path = try std.fmt.allocPrint(gpa, "{s}.txt", .{slot_dir});
            defer gpa.free(coordination_path);
            var buffer: [128]u8 = undefined;
            const contents = std.fmt.bufPrint(&buffer, "{d}\n{d}\n{d}\n{d}\n{d}", .{
                shared.handle,
                shared.size,
                shared.page_size,
                shared.control_offset,
                slot,
            }) catch unreachable; // five integers of at most twenty digits each fit the buffer
            try cwd.writeFile(io, .{ .sub_path = coordination_path, .data = contents });

            slot_exe.* = path;
            prepared += 1;
        }
        return .{ .gpa = gpa, .io = io, .control = control, .exe_paths = exe_paths };
    }

    pub fn deinit(self: *Session) void {
        for (self.exe_paths) |path| self.gpa.free(path);
        self.gpa.free(self.exe_paths);
        self.* = undefined;
    }

    /// Run each of `ordinals` in a process of its own and store what it
    /// observed at the same index of `outcomes`. Runs as many at once as the
    /// session has slots. While a process runs, the thread that owns its slot
    /// records the activity at the same index (`base.in_progress`), so the
    /// report of an interrupted run names the root the process is running.
    pub fn run(self: *Session, ordinals: []const u32, activities: []const base.in_progress.Activity, outcomes: []Outcome, stdio: Stdio) Allocator.Error!void {
        std.debug.assert(ordinals.len == outcomes.len);
        std.debug.assert(ordinals.len == activities.len);
        // Each index is written by the one worker that claimed it and read
        // only after every worker has finished.
        const stored = try self.gpa.alloc(bool, ordinals.len);
        defer self.gpa.free(stored);
        @memset(stored, false);
        var queue: Queue = .{ .session = self, .ordinals = ordinals, .activities = activities, .outcomes = outcomes, .stored = stored, .stdio = stdio };
        const worker_count = @min(self.exe_paths.len, ordinals.len);
        if (worker_count == 1) {
            queue.work(0);
        } else if (worker_count > 1) {
            const threads = try self.gpa.alloc(std.Thread, worker_count - 1);
            defer self.gpa.free(threads);
            var started: usize = 0;
            for (threads, 1..) |*thread, slot| {
                // A slot whose thread cannot start leaves its share of the
                // queue to the slots that did.
                thread.* = std.Thread.spawn(.{}, Queue.work, .{ &queue, @as(u32, @intCast(slot)) }) catch break;
                started += 1;
            }
            queue.work(0);
            for (threads[0..started]) |thread| thread.join();
        }
        if (queue.out_of_memory.load(.acquire)) {
            for (outcomes, stored) |*outcome, was_stored| {
                if (was_stored) outcome.deinit(self.gpa);
            }
            return error.OutOfMemory;
        }
    }

    const RunProcessError = Allocator.Error || std.process.SpawnError || std.process.Child.WaitError ||
        std.Io.File.OpenError || std.Io.File.StatError || std.Io.File.ReadPositionalError;

    /// The most a captured stream keeps of what a process wrote to it.
    const captured_output_limit = 1024 * 1024;

    /// Run one slot's executable to its exit. Captured streams go to files
    /// in the slot's directory instead of pipes, so the wait ends when the
    /// process does, whatever it left running with those streams open, and
    /// a process cannot stall on a full pipe.
    fn runProcess(self: *Session, exe_path: []const u8, stdio: Stdio) RunProcessError!std.process.RunResult {
        switch (stdio) {
            .captured => {
                // `prepare` built every executable path inside its slot's directory.
                const slot_dir = std.fs.path.dirname(exe_path).?;
                const cwd = std.Io.Dir.cwd();
                const stdout_path = try std.fs.path.join(self.gpa, &.{ slot_dir, "stdout" });
                defer self.gpa.free(stdout_path);
                const stderr_path = try std.fs.path.join(self.gpa, &.{ slot_dir, "stderr" });
                defer self.gpa.free(stderr_path);
                const stdout_file = try cwd.createFile(self.io, stdout_path, .{ .read = true });
                defer stdout_file.close(self.io);
                const stderr_file = try cwd.createFile(self.io, stderr_path, .{ .read = true });
                defer stderr_file.close(self.io);

                const term = try self.runToExit(.test_program, .{
                    .argv = &.{exe_path},
                    .stdin = .ignore,
                    .stdout = .{ .file = stdout_file },
                    .stderr = .{ .file = stderr_file },
                });

                const stdout = try self.readCaptured(stdout_file);
                errdefer self.gpa.free(stdout);
                const stderr = try self.readCaptured(stderr_file);
                return .{ .term = term, .stdout = stdout, .stderr = stderr };
            },
            .inherited, .interactive => {
                const term = try self.runToExit(if (stdio == .interactive) .repl_input else .test_program, .{ .argv = &.{exe_path} });
                // Zero-length allocations take no memory and cannot fail.
                return .{ .term = term, .stdout = try self.gpa.alloc(u8, 0), .stderr = try self.gpa.alloc(u8, 0) };
            },
        }
    }

    fn runToExit(self: *Session, kind: child_signals.Kind, options: std.process.SpawnOptions) RunProcessError!std.process.Child.Term {
        var signals: child_signals.Child = .{ .kind = kind };
        signals.beginSpawn();
        var child = std.process.spawn(self.io, options) catch |err| {
            signals.spawnFailed();
            return err;
        };
        defer signals.release();
        signals.started(child.id.?);
        defer signals.kill(&child, self.io);
        return signals.wait(&child, self.io);
    }

    /// Read what a process wrote to a captured stream's file, keeping the
    /// first `captured_output_limit` bytes and saying so when there was more.
    fn readCaptured(self: *Session, file: std.Io.File) RunProcessError![]u8 {
        const truncation_note = "\n[output truncated]\n";
        const length = (try file.stat(self.io)).size;
        const kept: usize = @intCast(@min(length, captured_output_limit));
        const note: []const u8 = if (length > captured_output_limit) truncation_note else "";
        const bytes = try self.gpa.alloc(u8, kept + note.len);
        errdefer self.gpa.free(bytes);
        const read = try file.readPositionalAll(self.io, bytes[0..kept], 0);
        @memcpy(bytes[read..][0..note.len], note);
        return self.gpa.realloc(bytes, read + note.len);
    }

    fn runOne(self: *Session, slot_index: u32, ordinal: u32, stdio: Stdio) Allocator.Error!Outcome {
        const slot = isolated.slotAt(self.control, slot_index);
        const layout = self.control.layout();
        const capacity = layout.event_capacity;
        slot.assign(layout, ordinal);

        const exe_path = self.exe_paths[slot_index];
        const run_result = self.runProcess(exe_path, stdio) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => |spawn_err| return .{
                .verdict = .{ .crashed = try std.fmt.allocPrint(self.gpa, "The isolated-effects process could not be run: {s}", .{@errorName(spawn_err)}) },
                // Zero-length allocations take no memory and cannot fail.
                .events = try self.gpa.alloc(Event, 0),
                .events_truncated = false,
                .expect_counts = try self.gpa.alloc(isolated.ExpectCounts, 0),
                .stdout = try self.gpa.alloc(u8, 0),
                .stderr = try self.gpa.alloc(u8, 0),
            },
        };
        errdefer {
            self.gpa.free(run_result.stdout);
            self.gpa.free(run_result.stderr);
        }

        var events: std.ArrayList(Event) = .empty;
        errdefer {
            for (events.items) |event| self.gpa.free(event.payload);
            events.deinit(self.gpa);
        }
        var crash_message: ?[]const u8 = null;
        var iterator = slot.events(capacity);
        while (iterator.next()) |event| switch (event.kind) {
            .dbg, .expect_failed => {
                const payload = try self.gpa.dupe(u8, event.payload);
                errdefer self.gpa.free(payload);
                try events.append(self.gpa, .{
                    .kind = if (event.kind == .dbg) .dbg else .expect_failed,
                    .payload = payload,
                });
            },
            // The first crash is the one that ended the Roc code.
            .crashed => if (crash_message == null) {
                crash_message = event.payload;
            },
        };

        const clean_exit = switch (run_result.term) {
            .exited => |code| code == 0,
            .signal, .stopped, .unknown => false,
        };
        var ending_buffer: [64]u8 = undefined;
        const ending = describeTermination(&ending_buffer, run_result.term);
        const verdict: Verdict = switch (slot.getState() orelse .runner_failed) {
            .returned => if (clean_exit)
                .{ .returned = slot.result != 0 }
            else if (crash_message) |message|
                .{ .crashed = try std.fmt.allocPrint(self.gpa, "The expect finished, but its process then {s}: {s}", .{ ending, message }) }
            else
                .{ .crashed = try std.fmt.allocPrint(self.gpa, "The expect finished, but its process then {s}.", .{ending}) },
            .crashed => crashed: {
                if (slot.reachedCheckedError()) break :crashed .checked_error;
                const message = try self.gpa.dupe(u8, crash_message orelse "The Roc program crashed.");
                if (slot.expectErrRegion()) |region| break :crashed .{ .expect_err = .{
                    .message = message,
                    .region_start = region.start,
                    .region_end = region.end,
                } };
                break :crashed .{ .crashed = message };
            },
            .runner_failed => if (crash_message) |message|
                .{ .crashed = try std.fmt.allocPrint(self.gpa, "The isolated-effects process could not load the compiled Roc program: {s}", .{message}) }
            else
                .{ .crashed = try self.gpa.dupe(u8, "The isolated-effects process could not load the compiled Roc program.") },
            .running => .{ .crashed = try std.fmt.allocPrint(self.gpa, "The process {s} before the expect finished.", .{ending}) },
            .assigned => if (crash_message) |message|
                .{ .crashed = try std.fmt.allocPrint(self.gpa, "The isolated-effects process {s} before running the expect: {s}", .{ ending, message }) }
            else
                .{ .crashed = try std.fmt.allocPrint(self.gpa, "The platform's isolated-effects host {s} without calling roc_isolated_run.", .{ending}) },
        };
        errdefer switch (verdict) {
            .returned => {},
            .crashed => |message| self.gpa.free(message),
            .expect_err => |failure| self.gpa.free(failure.message),
            .checked_error => {},
        };

        const expect_counts = try self.gpa.dupe(isolated.ExpectCounts, slot.expectCounts(layout));
        errdefer self.gpa.free(expect_counts);

        return .{
            .verdict = verdict,
            .events = try events.toOwnedSlice(self.gpa),
            .events_truncated = slot.events_truncated != 0,
            .expect_counts = expect_counts,
            .stdout = run_result.stdout,
            .stderr = run_result.stderr,
        };
    }
};

const Queue = struct {
    session: *Session,
    ordinals: []const u32,
    activities: []const base.in_progress.Activity,
    outcomes: []Outcome,
    stored: []bool,
    stdio: Stdio,
    next: std.atomic.Value(usize) = .init(0),
    out_of_memory: std.atomic.Value(bool) = .init(false),

    fn work(self: *Queue, slot: u32) void {
        while (!self.out_of_memory.load(.acquire)) {
            const index = self.next.fetchAdd(1, .acq_rel);
            if (index >= self.ordinals.len) return;
            const running = base.in_progress.begin(self.activities[index]);
            defer running.end();
            self.outcomes[index] = self.session.runOne(slot, self.ordinals[index], self.stdio) catch {
                self.out_of_memory.store(true, .release);
                return;
            };
            self.stored[index] = true;
        }
    }
};

fn describeTermination(buffer: []u8, term: std.process.Child.Term) []const u8 {
    return switch (term) {
        .exited => |code| std.fmt.bufPrint(buffer, "exited with code {d}", .{code}),
        .signal => |signal| std.fmt.bufPrint(buffer, "was ended by signal {d}", .{@backingInt(signal)}),
        .stopped => |signal| std.fmt.bufPrint(buffer, "was stopped by signal {d}", .{@backingInt(signal)}),
        .unknown => |status| std.fmt.bufPrint(buffer, "ended with status {d}", .{status}),
    } catch unreachable; // every description fits the buffer
}

test "termination descriptions" {
    var buffer: [64]u8 = undefined;
    try std.testing.expectEqualStrings("exited with code 3", describeTermination(&buffer, .{ .exited = 3 }));
    try std.testing.expectEqualStrings("ended with status 9", describeTermination(&buffer, .{ .unknown = 9 }));
}
