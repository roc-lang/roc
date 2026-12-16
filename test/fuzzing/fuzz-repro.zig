//! Runner to enable reproducing fuzzing failures.
//!
//! The default persistent mode fuzzer is really efficient, but can't be run from the command line.
//! This runners makes a simple script to reproduce failures from the command line (stdin, file, or
//! directory). Given a directory it replays every input in it, in name order, which is how
//! `zig build run-test-fuzz-corpus` replays the checked-in corpus in `test/fuzzing/corpus/`.

const std = @import("std");
const build_options = @import("build_options");
const fuzz_test = @import("fuzz_test");
const shim_io = @import("shim_io");

/// Lets a 32-bit Arm build ask the kernel its page size (see
/// `shim_io.page_size_max`).
pub const std_options: std.Options = .{
    .page_size_max = shim_io.page_size_max,
};

// TODO: add a func zig_pretty_print or something to dump the test case in a pretty printed format.
// For example, for intermediate IRs, would pretty print the input IR.
// Then make all the fuzzer implement it.
// Another option is just adding a debug flag that defaults to false that the repro script can turn on to print more.
// Also could just dump out a lot of state before panicking.

const MAX_SIZE = std.math.maxInt(u32);

// TODO: rethink this interface and make it simpler (probably with full cli arg passing and more flags).
const HELP =
    \\ This script will run a single iteration of a fuzz test.
    \\ It can read input in 4 ways:
    \\   1. With no args: reads from stdin
    \\   2. With file arg: reads from a file specified by the arg
    \\   3. With directory arg: runs every file directly in that directory, in name order
    \\   4. With `-b/--base64`: uses the base64 encoded arg as the repro input
    \\
    \\ Add `-v/--verbose` to get a more verbose print out.
    \\
;

/// Print the compiler configuration a target draws from `bytes` (the
/// specialization strategy, opt level and target), for the targets whose
/// input selects one, so every repro states the configuration it compiles.
fn describeInput(bytes: []const u8) void {
    if (@hasDecl(fuzz_test, "describeInput")) fuzz_test.describeInput(bytes);
}

/// CLI entrypoint for fuzzing failure reproducer.
pub fn main(init: std.process.Init) anyerror!void {
    var gpa_impl = std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer {
        _ = build_options.debugGpaOk(gpa_impl.deinit());
    }
    const gpa = gpa_impl.allocator();

    var args_list: std.ArrayList([]const u8) = .empty;
    defer args_list.deinit(gpa);
    var args_iter = try init.minimal.args.iterateAllocator(gpa);
    while (args_iter.next()) |arg| {
        try args_list.append(gpa, arg);
    }
    const args = args_list.items;

    var data: ?[]const u8 = null;
    var base64 = false;
    var verbose = false;

    for (args[1..]) |arg| {
        if (std.mem.eql(u8, arg, "-v") or std.mem.eql(u8, arg, "--verbose")) {
            verbose = true;
        } else if (std.mem.eql(u8, arg, "-b") or std.mem.eql(u8, arg, "--base64")) {
            base64 = true;
        } else if (std.mem.eql(u8, arg, "-h") or std.mem.eql(u8, arg, "--help")) {
            std.debug.print(HELP, .{});
            std.process.exit(0);
        } else if (data == null) {
            data = arg;
        } else {
            std.debug.print("unexpected arg: '{s}'\n", .{arg});
            std.process.exit(1);
        }
    }
    if (data == null) {
        if (base64) {
            std.debug.print("Reading from stdin doesn't support base64\n", .{});
            std.process.exit(1);
        }
        // No input data, just read from stdin.
        std.debug.print("Reading bytes for repro from stdin\n", .{});
        var read_buf: [4096]u8 = undefined;
        var stdin_reader = std.Io.File.stdin().readerStreaming(init.io, &read_buf);
        var contents: std.ArrayList(u8) = .empty;
        defer contents.deinit(gpa);
        while (true) {
            const buf = contents.addManyAsSlice(gpa, 4096) catch return error.OutOfMemory;
            const n = stdin_reader.interface.readSliceShort(buf) catch break;
            if (n == 0) break;
            contents.shrinkRetainingCapacity(contents.items.len - 4096 + n);
        }
        const bytes = contents.items;

        describeInput(bytes);
        fuzz_test.zig_fuzz_init();
        fuzz_test.zig_fuzz_test_inner(bytes.ptr, @intCast(bytes.len), verbose);
    } else if (base64) {
        // Read arg as base64 string.
        std.debug.print("Using bytes as base64 encoded repro: {s}\n", .{data.?});
        const decoded_size = try std.base64.standard.Decoder.calcSizeForSlice(data.?);
        const bytes = try gpa.alloc(u8, decoded_size);
        defer gpa.free(bytes);

        try std.base64.standard.Decoder.decode(bytes, data.?);
        describeInput(bytes);
        fuzz_test.zig_fuzz_init();
        fuzz_test.zig_fuzz_test_inner(bytes.ptr, @intCast(bytes.len), verbose);
    } else if (try isDirectory(init.io, data.?)) {
        try replayDirectory(gpa, init.io, data.?, verbose);
    } else {
        // Read file pointed to by arg.
        std.debug.print("Reading bytes for repro from {s}\n", .{data.?});
        const bytes = try std.Io.Dir.cwd().readFileAllocOptions(init.io, data.?, gpa, .limited(@intCast(MAX_SIZE)), std.mem.Alignment.of(u8), null);
        defer gpa.free(bytes);

        describeInput(bytes);
        fuzz_test.zig_fuzz_init();
        fuzz_test.zig_fuzz_test_inner(bytes.ptr, @intCast(bytes.len), verbose);
    }
}

fn isDirectory(io: std.Io, path: []const u8) std.Io.Dir.StatFileError!bool {
    const stat = try std.Io.Dir.cwd().statFile(io, path, .{});
    return stat.kind == .directory;
}

/// Runs every regular file directly inside `dir_path` through the fuzz test, in
/// name order, as AFL++'s persistent mode does: one `zig_fuzz_init`, then one
/// `zig_fuzz_test_inner` per input. Each input's name is printed before it runs,
/// so a crash's stack trace follows the name of the input that caused it.
/// Names starting with `.` are skipped. An empty directory is an error, so a
/// misspelled or emptied corpus cannot pass by replaying nothing.
const ReplayError = std.Io.Dir.OpenError || std.Io.Dir.Iterator.Error || std.Io.Dir.ReadFileAllocError || std.mem.Allocator.Error;

fn replayDirectory(gpa: std.mem.Allocator, io: std.Io, dir_path: []const u8, verbose: bool) ReplayError!void {
    var dir = try std.Io.Dir.cwd().openDir(io, dir_path, .{ .iterate = true });
    defer dir.close(io);

    var names: std.ArrayList([]const u8) = .empty;
    defer {
        for (names.items) |name| gpa.free(name);
        names.deinit(gpa);
    }
    var it = dir.iterate();
    while (try it.next(io)) |entry| {
        if (entry.kind != .file or std.mem.startsWith(u8, entry.name, ".")) continue;
        try names.append(gpa, try gpa.dupe(u8, entry.name));
    }
    std.mem.sort([]const u8, names.items, {}, lessThanName);

    if (names.items.len == 0) {
        std.debug.print("No inputs to replay in {s}\n", .{dir_path});
        std.process.exit(1);
    }

    fuzz_test.zig_fuzz_init();
    for (names.items) |name| {
        std.debug.print("Replaying {s}/{s}\n", .{ dir_path, name });
        const bytes = try dir.readFileAllocOptions(io, name, gpa, .limited(@intCast(MAX_SIZE)), std.mem.Alignment.of(u8), null);
        defer gpa.free(bytes);
        fuzz_test.zig_fuzz_test_inner(bytes.ptr, @intCast(bytes.len), verbose);
    }
    std.debug.print("Replayed {d} inputs from {s}\n", .{ names.items.len, dir_path });
}

fn lessThanName(_: void, lhs: []const u8, rhs: []const u8) bool {
    return std.mem.order(u8, lhs, rhs) == .lt;
}
