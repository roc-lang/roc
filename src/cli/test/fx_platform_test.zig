//! Integration tests for the fx platform with effectful functions.
//!
//! Tests that platform-provided hosted functions (like Stdout.line! and Stderr.line!)
//! can be properly invoked from Roc applications.
//!
//! NOTE: These tests depend on the roc binary being built via build.zig. The test step
//! has a dependency on roc, so the binary will be built automatically before tests run.
//!
//! IMPORTANT: Do NOT use --no-cache when running roc. The interpreted host doesn't change between
//! tests (we're testing app behaviour, not the platform), so using --no-cache would force unnecessary
//! re-linking on every test, making the test run much slower than is necessary.
//!
//! The shared IO-spec matrix is owned by the parallel CLI platform runner.
//! This file keeps fx-specific tests that are not covered by that matrix.

const std = @import("std");
const builtin = @import("builtin");
const roc_target = @import("roc_target");
const testing = std.testing;
const util = @import("util.zig");
const fx_test_specs = @import("fx_test_specs.zig");

const FxPlatformTestError = util.RocRunError || util.ChildTimeoutError || util.ResultCheckError || std.mem.Allocator.Error || std.Io.Dir.RealPathFileAllocError || std.Io.Dir.CreateDirPathError || std.Io.Dir.ReadFileAllocError || std.Io.Dir.WriteFileError || error{
    NativeBackendBuildFailed,
    DivisionByZeroNotHandled,
    StackOverflowNotHandled,
    StaticDataHostBinaryContainsComptimeOnlyString,
    StaticDataHostBinaryMissingString,
    StaticDataHostTestFailed,
    TestExpectedEqual,
    TestExpectedStartsWith,
    TestUnexpectedResult,
    UnexpectedExitCode,
    UnexpectedTermination,
};

// Wire up tests from fx_test_specs module
comptime {
    std.testing.refAllDecls(fx_test_specs);
}

fn runNativeBackendHostSelfTest(
    allocator: std.mem.Allocator,
    roc_file: []const u8,
    opt_flag: []const u8,
    output_basename: []const u8,
    self_test_flag: []const u8,
) FxPlatformTestError!std.process.RunResult {
    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();

    const tmp_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_path);

    const output_path = try std.fs.path.join(allocator, &.{ tmp_path, output_basename });
    defer allocator.free(output_path);

    const cache_path = try std.fs.path.join(allocator, &.{ tmp_path, "roc-cache" });
    defer allocator.free(cache_path);
    try tmp_dir.dir.createDirPath(std.testing.io, "roc-cache");

    const zig_local_cache_path = try std.fs.path.join(allocator, &.{ tmp_path, "zig-local-cache" });
    defer allocator.free(zig_local_cache_path);
    try tmp_dir.dir.createDirPath(std.testing.io, "zig-local-cache");

    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output_path});
    defer allocator.free(output_arg);

    // In Zig 0.16, Environ.Block is GlobalBlock on Windows (PEB-backed) vs PosixBlock on POSIX.
    const environ: std.process.Environ = if (@import("builtin").os.tag == .windows) .{
        .block = .global,
    } else blk: {
        const env_ptr: [*:null]const ?[*:0]const u8 = @ptrCast(std.c.environ);
        break :blk .{ .block = .{ .slice = std.mem.sliceTo(env_ptr, null) } };
    };
    var env_map = try environ.createMap(allocator);
    defer env_map.deinit();
    try env_map.put("ROC_CACHE_DIR", cache_path);
    try env_map.put("ZIG_LOCAL_CACHE_DIR", zig_local_cache_path);

    const build_result = try util.runChildWithTimeout(std.testing.io, allocator, &[_][]const u8{
        util.roc_binary_path,
        "build",
        opt_flag,
        output_arg,
        roc_file,
    }, .{
        .env_map = &env_map,
        .max_output_bytes = 10 * 1024 * 1024,
    });
    defer allocator.free(build_result.stdout);
    defer allocator.free(build_result.stderr);

    switch (build_result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("roc build {s} failed with exit code {}\n", .{ opt_flag, code });
                std.debug.print("STDOUT: {s}\n", .{build_result.stdout});
                std.debug.print("STDERR: {s}\n", .{build_result.stderr});
                return error.NativeBackendBuildFailed;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("roc build {s} terminated abnormally: {}\n", .{ opt_flag, build_result.term });
            std.debug.print("STDOUT: {s}\n", .{build_result.stdout});
            std.debug.print("STDERR: {s}\n", .{build_result.stderr});
            return error.NativeBackendBuildFailed;
        },
    }

    return try util.runChildWithTimeout(std.testing.io, allocator, &[_][]const u8{
        output_path,
        self_test_flag,
    }, .{
        .max_output_bytes = 10 * 1024 * 1024,
    });
}

fn buildAndRunDevBackendApp(
    allocator: std.mem.Allocator,
    roc_file: []const u8,
    output_basename: []const u8,
    inspect_output: ?*const fn (std.mem.Allocator, []const u8) FxPlatformTestError!void,
    /// Arguments `roc build` takes after `--opt=dev`.
    extra_args: []const []const u8,
) FxPlatformTestError!std.process.RunResult {
    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();

    const tmp_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_path);

    const output_path = try std.fs.path.join(allocator, &.{ tmp_path, output_basename });
    defer allocator.free(output_path);

    const cache_path = try std.fs.path.join(allocator, &.{ tmp_path, "roc-cache" });
    defer allocator.free(cache_path);
    try tmp_dir.dir.createDirPath(std.testing.io, "roc-cache");

    const zig_local_cache_path = try std.fs.path.join(allocator, &.{ tmp_path, "zig-local-cache" });
    defer allocator.free(zig_local_cache_path);
    try tmp_dir.dir.createDirPath(std.testing.io, "zig-local-cache");

    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output_path});
    defer allocator.free(output_arg);

    // In Zig 0.16, Environ.Block is GlobalBlock on Windows (PEB-backed) vs PosixBlock on POSIX.
    const environ: std.process.Environ = if (@import("builtin").os.tag == .windows) .{
        .block = .global,
    } else blk: {
        const env_ptr: [*:null]const ?[*:0]const u8 = @ptrCast(std.c.environ);
        break :blk .{ .block = .{ .slice = std.mem.sliceTo(env_ptr, null) } };
    };
    var env_map = try environ.createMap(allocator);
    defer env_map.deinit();
    try env_map.put("ROC_CACHE_DIR", cache_path);
    try env_map.put("ZIG_LOCAL_CACHE_DIR", zig_local_cache_path);

    var argv: std.ArrayList([]const u8) = .empty;
    defer argv.deinit(allocator);
    try argv.appendSlice(allocator, &.{ util.roc_binary_path, "build", "--opt=dev" });
    try argv.appendSlice(allocator, extra_args);
    try argv.appendSlice(allocator, &.{ output_arg, roc_file });
    const build_result = try util.runChildWithTimeout(std.testing.io, allocator, argv.items, .{
        .env_map = &env_map,
        .max_output_bytes = 10 * 1024 * 1024,
    });
    defer allocator.free(build_result.stdout);
    defer allocator.free(build_result.stderr);

    switch (build_result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("roc build --opt=dev failed with exit code {}\n", .{code});
                std.debug.print("STDOUT: {s}\n", .{build_result.stdout});
                std.debug.print("STDERR: {s}\n", .{build_result.stderr});
                return error.NativeBackendBuildFailed;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("roc build --opt=dev terminated abnormally: {}\n", .{build_result.term});
            std.debug.print("STDOUT: {s}\n", .{build_result.stdout});
            std.debug.print("STDERR: {s}\n", .{build_result.stderr});
            return error.NativeBackendBuildFailed;
        },
    }

    if (inspect_output) |inspect| {
        try inspect(allocator, output_path);
    }

    return try util.runChildWithTimeout(std.testing.io, allocator, &[_][]const u8{output_path}, .{
        .max_output_bytes = 10 * 1024 * 1024,
    });
}

fn expectInterpreterRuntimeStackOverflow() FxPlatformTestError!void {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/stack_overflow_runtime.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    switch (run_result.term) {
        .exited => |code| {
            if (code != 1) {
                std.debug.print("Unexpected interpreter exit code: {}\n", .{code});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.UnexpectedExitCode;
            }
            try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") != null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "This Roc program overflowed its stack memory") != null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "divided by zero") == null);
        },
        .signal, .stopped, .unknown => {
            std.debug.print("Unexpected interpreter termination: {}\n", .{run_result.term});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.UnexpectedTermination;
        },
    }
}

fn expectDevRuntimeStackOverflow() FxPlatformTestError!void {
    const allocator = testing.allocator;

    const run_result = try runNativeBackendHostSelfTest(
        allocator,
        "test/fx/hello_world.roc",
        "--opt=dev",
        "fx_dev_host_test",
        "--host-test-stack-overflow",
    );
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    switch (run_result.term) {
        .exited => |code| {
            if (code != 134) {
                std.debug.print("Unexpected dev exit code: {}\n", .{code});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.UnexpectedExitCode;
            }
            try testing.expect(std.mem.find(u8, run_result.stderr, "This Roc application overflowed its stack memory and crashed.") != null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "divided by zero") == null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") == null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "panic:") == null);
        },
        .signal => |sig| {
            std.debug.print("Host self-test crashed with signal {}\n", .{sig});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.StackOverflowNotHandled;
        },
        .stopped, .unknown => {
            std.debug.print("Unexpected dev termination: {}\n", .{run_result.term});
            return error.UnexpectedTermination;
        },
    }
}

fn expectInterpreterRuntimeDivisionByZero() FxPlatformTestError!void {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/division_by_zero.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    switch (run_result.term) {
        .exited => |code| {
            if (code != 1) {
                std.debug.print("Unexpected interpreter exit code: {}\n", .{code});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.UnexpectedExitCode;
            }
            try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") != null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "I64 division by zero") != null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "overflowed its stack memory") == null);
        },
        .signal, .stopped, .unknown => {
            std.debug.print("Unexpected interpreter termination: {}\n", .{run_result.term});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.UnexpectedTermination;
        },
    }
}

fn expectDevRuntimeDivisionByZero() FxPlatformTestError!void {
    const allocator = testing.allocator;

    const run_result = try buildAndRunDevBackendApp(
        allocator,
        "test/fx/division_by_zero.roc",
        "fx_dev_division_by_zero",
        null,
        &.{},
    );
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    switch (run_result.term) {
        .exited => |code| {
            if (code != 1) {
                std.debug.print("Unexpected dev exit code: {}\n", .{code});
                std.debug.print("STDOUT: {s}\n", .{run_result.stdout});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.UnexpectedExitCode;
            }
            try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") != null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "I64 division by zero") != null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "overflowed its stack memory") == null);
            try testing.expect(std.mem.find(u8, run_result.stderr, "panic:") == null);
        },
        .signal => |sig| {
            std.debug.print("Dev runtime division by zero crashed with signal {}\n", .{sig});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.DivisionByZeroNotHandled;
        },
        .stopped, .unknown => {
            std.debug.print("Unexpected dev termination: {}\n", .{run_result.term});
            return error.UnexpectedTermination;
        },
    }
}

// IO spec helper for narrow fx-only Zig tests. The broad shared IO-spec matrix
// runs through the parallel CLI platform runner.
fn runIoSpecTest(comptime opt_flag: []const u8, spec: fx_test_specs.TestSpec) FxPlatformTestError!void {
    const allocator = testing.allocator;

    const result = util.runRocCommand(std.testing.io, allocator, &.{ opt_flag, spec.roc_file, "--test", spec.io_spec }) catch |err| {
        std.debug.print("\n[FAIL] {s} ({s}): failed to run: {}\n", .{ spec.roc_file, opt_flag, err });
        return err;
    };
    defer allocator.free(result.stdout);
    defer allocator.free(result.stderr);

    util.checkTestSuccess(result) catch |err| {
        std.debug.print("\n[FAIL] {s} ({s}): {}\n", .{ spec.roc_file, opt_flag, err });
        if (spec.description.len > 0) {
            std.debug.print("       Description: {s}\n", .{spec.description});
        }
        return err;
    };
}

/// Run one self-test mode of the provided-callable host and require it to
/// report `<self_test_name> ok` without leaking or panicking.
fn expectProvidedCallableHostSelfTest(
    opt_flag: []const u8,
    output_basename: []const u8,
    self_test_flag: []const u8,
    self_test_name: []const u8,
) FxPlatformTestError!void {
    const allocator = testing.allocator;
    const run_result = try runNativeBackendHostSelfTest(
        allocator,
        "test/provided-callable-host/app.roc",
        opt_flag,
        output_basename,
        self_test_flag,
    );
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    switch (run_result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("{s} test exited with code {}\n", .{ self_test_name, code });
                std.debug.print("STDOUT: {s}\n", .{run_result.stdout});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.UnexpectedExitCode;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("{s} test terminated abnormally: {}\n", .{ self_test_name, run_result.term });
            std.debug.print("STDOUT: {s}\n", .{run_result.stdout});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.UnexpectedTermination;
        },
    }

    const success = try std.fmt.allocPrint(allocator, "{s} ok", .{self_test_name});
    defer allocator.free(success);
    try testing.expect(std.mem.find(u8, run_result.stderr, success) != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "[Roc Memory Info]") == null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "panic") == null);
}

fn expectProvidedBoxedCallableDrop(opt_flag: []const u8, output_basename: []const u8) FxPlatformTestError!void {
    try expectProvidedCallableHostSelfTest(
        opt_flag,
        output_basename,
        "--run-provided-boxed-callable-drop",
        "provided boxed callable drop",
    );
}

test "fx platform boxed erased callable host boundary (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.host_boxed_fn_boundary_test);
}

test "fx platform boxed erased callable host boundary (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.host_boxed_fn_boundary_test);
}

test "fx platform boxed erased callable host boundary (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.host_boxed_fn_boundary_test);
}

test "fx platform stream left with break is released at loop exit (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.loop_break_release_test);
}

test "fx platform stream left with break is released at loop exit (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.loop_break_release_test);
}

test "fx platform stream left with break is released at loop exit (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.loop_break_release_test);
}

test "fx platform host unwinds through Roc frames with call frame information (interpreter)" {
    if (!unwindCheckSupported()) return error.SkipZigTest;
    try runIoSpecTest("--opt=interpreter", fx_test_specs.unwind_through_roc_test);
}

test "fx platform host unwinds through Roc frames with call frame information (dev backend)" {
    if (!unwindCheckSupported()) return error.SkipZigTest;
    try runIoSpecTest("--opt=dev", fx_test_specs.unwind_through_roc_test);
}

test "fx platform host unwinds through Roc frames with call frame information (speed backend)" {
    if (!unwindCheckSupported()) return error.SkipZigTest;
    try runIoSpecTest("--opt=speed", fx_test_specs.unwind_through_roc_test);
}

/// Where `unwind_check!` has an unwinder to walk with: the fx platform links
/// LLVM's libunwind on its Linux targets, and macOS has one in libSystem.
fn unwindCheckSupported() bool {
    return builtin.os.tag == .linux or builtin.os.tag == .macos;
}

test "every function of a dev-built Linux executable's app is in its .eh_frame_hdr search table" {
    if (builtin.os.tag != .linux) return error.SkipZigTest;
    const target = switch (roc_target.classifyCpuArch(builtin.cpu.arch)) {
        .x86_64 => "--target=x64musl",
        .aarch64 => "--target=arm64musl",
        .aarch64_be, .arm, .wasm32, .other => return error.SkipZigTest,
    };
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = util.tmpDir(testing.io);
    defer tmp.cleanup();
    const dir = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(dir);
    const output = try std.fs.path.join(allocator, &.{ dir, "program" });
    defer allocator.free(output);
    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output});
    defer allocator.free(output_arg);
    const build = try util.runChildWithTimeout(io, allocator, &.{
        util.roc_binary_path, "build", "--opt=dev", target, output_arg, "test/fx/unwind_through_roc.roc",
    }, .{ .max_output_bytes = 10 * 1024 * 1024 });
    defer allocator.free(build.stdout);
    defer allocator.free(build.stderr);
    if (build.term != .exited or build.term.exited != 0) {
        std.debug.print("dev build {s}: {any}\n{s}\n{s}\n", .{ target, build.term, build.stdout, build.stderr });
        return error.TestUnexpectedResult;
    }
    const bytes = try tmp.dir.readFileAlloc(io, "program", allocator, .unlimited);
    defer allocator.free(bytes);
    try expectAppFunctionsInSearchTable(bytes);
}

/// Look each function of `elf`'s app region (its last executable segment,
/// which the fast dev link appends) up in its `.eh_frame_hdr` search table,
/// as an unwinder does, and check the FDE found covers it.
fn expectAppFunctionsInSearchTable(elf: []const u8) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    const Segment = struct { kind: u32, flags: u32, offset: u64, vaddr: u64, filesz: u64 };
    const phoff: usize = @intCast(std.mem.readInt(u64, elf[32..40], .little));
    const phsize = std.mem.readInt(u16, elf[54..56], .little);
    const phnum = std.mem.readInt(u16, elf[56..58], .little);
    var app: ?Segment = null;
    var header: ?Segment = null;
    var loads: [16]Segment = undefined;
    var load_count: usize = 0;
    for (0..phnum) |index| {
        const at = phoff + index * phsize;
        const segment: Segment = .{
            .kind = std.mem.readInt(u32, elf[at..][0..4], .little),
            .flags = std.mem.readInt(u32, elf[at + 4 ..][0..4], .little),
            .offset = std.mem.readInt(u64, elf[at + 8 ..][0..8], .little),
            .vaddr = std.mem.readInt(u64, elf[at + 16 ..][0..8], .little),
            .filesz = std.mem.readInt(u64, elf[at + 32 ..][0..8], .little),
        };
        if (segment.kind == 1) {
            loads[load_count] = segment;
            load_count += 1;
            if (segment.flags & 1 != 0 and (app == null or segment.vaddr > app.?.vaddr)) app = segment;
        }
        if (segment.kind == 0x6474e550) header = segment; // PT_GNU_EH_FRAME
    }
    const Reader = struct {
        elf: []const u8,
        loads: []const Segment,
        fn at(self: @This(), vaddr: u64) error{TestUnexpectedResult}![]const u8 {
            for (self.loads) |load| {
                if (vaddr >= load.vaddr and vaddr < load.vaddr + load.filesz) return self.elf[@intCast(load.offset + (vaddr - load.vaddr))..];
            }
            return error.TestUnexpectedResult;
        }
    };
    const reader: Reader = .{ .elf = elf, .loads = loads[0..load_count] };
    const hdr_vaddr = header.?.vaddr;
    const hdr = elf[@intCast(header.?.offset)..][0..@intCast(header.?.filesz)];
    // Version 1; a PC-relative section pointer, a 4-byte count and a table
    // of 4-byte offsets from the header.
    try testing.expectEqualSlices(u8, &.{ 1, 0x1b, 0x03, 0x3b }, hdr[0..4]);
    const count = std.mem.readInt(u32, hdr[8..12], .little);
    try testing.expect(count != 0);
    const Entry = struct { start: u64, fde: u64 };
    const entry = struct {
        fn get(table: []const u8, base: u64, index: usize) Entry {
            const start = std.mem.readInt(i32, table[index * 8 ..][0..4], .little);
            const fde = std.mem.readInt(i32, table[index * 8 + 4 ..][0..4], .little);
            return .{ .start = @intCast(@as(i64, @intCast(base)) + start), .fde = @intCast(@as(i64, @intCast(base)) + fde) };
        }
    }.get;
    const table = hdr[12..][0 .. @as(usize, count) * 8];
    for (1..count) |index| try testing.expect(entry(table, hdr_vaddr, index - 1).start < entry(table, hdr_vaddr, index).start);

    // The section header table's symbol table.
    const shoff: usize = @intCast(std.mem.readInt(u64, elf[40..48], .little));
    const shsize = std.mem.readInt(u16, elf[58..60], .little);
    const shnum = std.mem.readInt(u16, elf[60..62], .little);
    var functions: usize = 0;
    for (0..shnum) |section| {
        const sh = elf[shoff + section * shsize ..][0..shsize];
        if (std.mem.readInt(u32, sh[4..8], .little) != 2) continue; // SHT_SYMTAB
        const symbols = elf[@intCast(std.mem.readInt(u64, sh[24..32], .little))..][0..@intCast(std.mem.readInt(u64, sh[32..40], .little))];
        var at: usize = 0;
        while (at + 24 <= symbols.len) : (at += 24) {
            if (symbols[at + 4] & 0xf != 2) continue; // STT_FUNC
            const value = std.mem.readInt(u64, symbols[at + 8 ..][0..8], .little);
            if (value < app.?.vaddr or value >= app.?.vaddr + app.?.filesz) continue;
            functions += 1;
            // The last entry at or before the function.
            var low: usize = 0;
            var high: usize = count;
            while (high - low > 1) {
                const mid = low + (high - low) / 2;
                if (entry(table, hdr_vaddr, mid).start <= value) low = mid else high = mid;
            }
            const found = entry(table, hdr_vaddr, low);
            const fde = try reader.at(found.fde);
            // The FDE's PC-relative start and its range.
            const pc_begin: u64 = @intCast(@as(i64, @intCast(found.fde + 8)) + std.mem.readInt(i32, fde[8..12], .little));
            const pc_range = std.mem.readInt(u32, fde[12..16], .little);
            try testing.expectEqual(found.start, pc_begin);
            if (!(pc_begin <= value and value < pc_begin + pc_range)) {
                std.debug.print("no FDE covers the function at 0x{x}\n", .{value});
                return error.TestUnexpectedResult;
            }
        }
    }
    try testing.expect(functions != 0);
}

test "fx platform value a branch never reads is released at the branch entry (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.branch_entry_release_test);
}

test "fx platform value a branch never reads is released at the branch entry (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.branch_entry_release_test);
}

test "fx platform value a branch never reads is released at the branch entry (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.branch_entry_release_test);
}

test "fx platform join parameter is released right after the join body's last read (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.join_param_release_test);
}

test "fx platform join parameter is released right after the join body's last read (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.join_param_release_test);
}

test "fx platform join parameter is released right after the join body's last read (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.join_param_release_test);
}

test "fx platform record field is released right after its last read (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.record_field_release_test);
}

test "fx platform record field is released right after its last read (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.record_field_release_test);
}

test "fx platform record field is released right after its last read (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.record_field_release_test);
}

test "fx platform returned record storing a value directly and in a nested record (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.result_shares_nested_part_test);
}

test "fx platform returned record storing a value directly and in a nested record (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.result_shares_nested_part_test);
}

test "fx platform returned record storing a value directly and in a nested record (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.result_shares_nested_part_test);
}

test "fx platform tail call with a constant argument keeps the count of the caller's argument (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.constant_loop_argument_test);
}

test "fx platform tail call with a constant argument keeps the count of the caller's argument (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.constant_loop_argument_test);
}

test "fx platform tail call with a constant argument keeps the count of the caller's argument (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.constant_loop_argument_test);
}

test "fx platform promoted byte-append loop matches a byte-at-a-time construction (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.le_bytes_append_loop_test);
}

test "fx platform promoted byte-append loop matches a byte-at-a-time construction (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.le_bytes_append_loop_test);
}

test "fx platform promoted byte-append loop matches a byte-at-a-time construction (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.le_bytes_append_loop_test);
}

test "fx platform cold-path list literal and List.with_capacity (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.issue_12196_cold_list_builds_test);
}

test "fx platform cold-path list literal and List.with_capacity (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.issue_12196_cold_list_builds_test);
}

test "fx platform shared tag-independent prefix keeps results and effect order (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.issue_13026_shared_prefix_test);
}

test "fx platform shared tag-independent prefix keeps results and effect order (size backend)" {
    try runIoSpecTest("--opt=size", fx_test_specs.issue_13026_shared_prefix_test);
}

test "fx platform shared tag-independent prefix keeps results and effect order (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.issue_13026_shared_prefix_test);
}

test "fx platform taken field passed to an owned variant is released once (interpreter)" {
    try runIoSpecTest("--opt=interpreter", fx_test_specs.take_binding_alias_owned_variant_test);
}

test "fx platform taken field passed to an owned variant is released once (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.take_binding_alias_owned_variant_test);
}

test "fx platform taken field passed to an owned variant is released once (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.take_binding_alias_owned_variant_test);
}

test "fx platform inline list fast paths and their slow arms (dev backend)" {
    try runIoSpecTest("--opt=dev", fx_test_specs.inline_list_slow_arms_test);
}

test "fx platform inline list fast paths and their slow arms (speed backend)" {
    try runIoSpecTest("--opt=speed", fx_test_specs.inline_list_slow_arms_test);
}

/// Repro for https://github.com/roc-lang/roc/issues/10770: one boxed callable
/// stored in two fields of a provided root's result is one heap allocation, so
/// the host must receive the same erased-callable pointer for both fields.
fn expectProvidedBoxedCallableIdentity(opt_flag: []const u8, output_basename: []const u8) FxPlatformTestError!void {
    try expectProvidedCallableHostSelfTest(
        opt_flag,
        output_basename,
        "--run-provided-boxed-callable-identity",
        "provided boxed callable identity",
    );
}

test "fx platform provided root drops boxed callable (dev backend)" {
    try expectProvidedBoxedCallableDrop("--opt=dev", "fx_provided_boxed_callable_drop_dev");
}

test "fx platform provided root drops boxed callable (speed backend)" {
    try expectProvidedBoxedCallableDrop("--opt=speed", "fx_provided_boxed_callable_drop_speed");
}

test "fx platform provided root preserves boxed callable identity (dev backend)" {
    try expectProvidedBoxedCallableIdentity("--opt=dev", "fx_provided_boxed_callable_identity_dev");
}

test "fx platform provided root preserves boxed callable identity (speed backend)" {
    try expectProvidedBoxedCallableIdentity("--opt=speed", "fx_provided_boxed_callable_identity_speed");
}

/// Repro for https://github.com/roc-lang/roc/issues/10775: a boxed callable the
/// host owns stays callable after the provided root that produced it returned,
/// so invoking it through the erased-callable ABI must return 42.
fn expectProvidedBoxedCallablePostRootCall(opt_flag: []const u8, output_basename: []const u8) FxPlatformTestError!void {
    try expectProvidedCallableHostSelfTest(
        opt_flag,
        output_basename,
        "--run-provided-boxed-callable-post-root-call",
        "provided boxed callable post-root call",
    );
}

test "fx platform host calls boxed callable after provided root returns (interpreter)" {
    try expectProvidedBoxedCallablePostRootCall("--opt=interpreter", "fx_provided_boxed_callable_post_root_call_interpreter");
}

test "fx platform host calls boxed callable after provided root returns (dev backend)" {
    try expectProvidedBoxedCallablePostRootCall("--opt=dev", "fx_provided_boxed_callable_post_root_call_dev");
}

test "fx platform host calls boxed callable after provided root returns (speed backend)" {
    try expectProvidedBoxedCallablePostRootCall("--opt=speed", "fx_provided_boxed_callable_post_root_call_speed");
}

/// Repro for https://github.com/roc-lang/roc/issues/12025: a provided root
/// returns a boxed callable stored in a top-level constant, and the host's later
/// invocations of it through the erased-callable ABI must return 42 and 43.
fn expectProvidedConstantBoxedCallableCall(opt_flag: []const u8, output_basename: []const u8) FxPlatformTestError!void {
    try expectProvidedCallableHostSelfTest(
        opt_flag,
        output_basename,
        "--run-provided-constant-boxed-callable-call",
        "provided constant boxed callable call",
    );
}

test "fx platform host calls constant boxed callable after provided root returns (interpreter)" {
    try expectProvidedConstantBoxedCallableCall("--opt=interpreter", "fx_provided_constant_boxed_callable_call_interpreter");
}

test "fx platform host calls constant boxed callable after provided root returns (dev backend)" {
    try expectProvidedConstantBoxedCallableCall("--opt=dev", "fx_provided_constant_boxed_callable_call_dev");
}

test "fx platform host calls constant boxed callable after provided root returns (speed backend)" {
    try expectProvidedConstantBoxedCallableCall("--opt=speed", "fx_provided_constant_boxed_callable_call_speed");
}

test "fx platform direct run preserves RocOps after F32.abs before list allocation" {
    const allocator = testing.allocator;

    // Repro for https://github.com/roc-lang/roc/issues/9846:
    // direct-run should preserve RocOps across F32.abs and the later list allocation.
    const result = try util.runRocCommand(std.testing.io, allocator, &.{
        "test/fx/issue_9846_direct_abs_list.roc",
        "--test",
        "1>count 1",
    });
    defer allocator.free(result.stdout);
    defer allocator.free(result.stderr);

    try util.checkTestSuccess(result);
}

test "provided static data exports are host-linkable readonly constants" {
    try expectStaticDataHostConstants(&.{});
}

test "boxy provided static data exports are host-linkable readonly constants" {
    try expectStaticDataHostConstants(&.{"--specialize=no"});
}

test "Linux executable builds use static PIE with platform-owned and default startup" {
    if (builtin.os.tag != .linux) return error.SkipZigTest;
    const target = switch (roc_target.classifyCpuArch(builtin.cpu.arch)) {
        .x86_64 => "--target=x64musl",
        .aarch64 => "--target=arm64musl",
        .aarch64_be, .arm, .wasm32, .other => return error.SkipZigTest,
    };
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = util.tmpDir(testing.io);
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "default.roc", .data =
        \\main! = |_args| {
        \\    echo!("PIE")
        \\    Ok({})
        \\}
    });
    const default_source = try tmp.dir.realPathFileAlloc(io, "default.roc", allocator);
    defer allocator.free(default_source);
    const dir = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(dir);
    const output = try std.fs.path.join(allocator, &.{ dir, "program" });
    defer allocator.free(output);
    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output});
    defer allocator.free(output_arg);

    const Case = struct { opt: []const u8, strategy: []const u8 };
    for ([_]Case{
        .{ .opt = "--opt=speed", .strategy = "--specialize=yes" },
        .{ .opt = "--opt=size", .strategy = "--specialize=yes" },
        .{ .opt = "--opt=dev", .strategy = "--specialize=yes" },
        .{ .opt = "--opt=dev", .strategy = "--specialize=no" },
        .{ .opt = "--opt=interpreter", .strategy = "--specialize=yes" },
    }) |case| {
        for ([_]bool{ false, true }) |default_platform| {
            const source = if (default_platform) default_source else "test/fx/dict_pseudo_seed_repro.roc";
            const build = try util.runChildWithTimeout(io, allocator, &.{
                util.roc_binary_path, "build", target, case.opt, case.strategy, output_arg, source,
            }, .{ .max_output_bytes = 10 * 1024 * 1024 });
            defer allocator.free(build.stdout);
            defer allocator.free(build.stderr);
            if (build.term != .exited or build.term.exited != 0) {
                std.debug.print("PIE build {s} {s}, default={}: {any}\n{s}\n{s}\n", .{ case.opt, case.strategy, default_platform, build.term, build.stdout, build.stderr });
                return error.TestUnexpectedResult;
            }
            const bytes = try tmp.dir.readFileAlloc(io, "program", allocator, .unlimited);
            defer allocator.free(bytes);
            try testing.expectEqualStrings("\x7fELF", bytes[0..4]);
            try testing.expectEqual(@as(u8, 2), bytes[4]); // ELF64
            try testing.expectEqual(@as(u16, 3), std.mem.readInt(u16, bytes[16..18], .little)); // ET_DYN
            const phoff: usize = @intCast(std.mem.readInt(u64, bytes[32..40], .little));
            const phsize = std.mem.readInt(u16, bytes[54..56], .little);
            const phnum = std.mem.readInt(u16, bytes[56..58], .little);
            const size_build = std.mem.eql(u8, case.opt, "--opt=size");
            if (size_build) {
                try testing.expect(std.mem.find(u8, bytes, ".symtab\x00") == null);
                try testing.expect(std.mem.find(u8, bytes, ".note.gnu.build-id\x00") != null);
                try testing.expect(std.mem.find(u8, bytes, ".eh_frame_hdr\x00") != null);
                if (default_platform) {
                    try testing.expect(std.mem.find(u8, bytes, "Unable to allocate command-line arguments") == null);
                    // One page of headers, three of code, then the packed data
                    // and section table. The speed runtime alone exceeds this
                    // code budget, even without argv conversion (#14484).
                    if (builtin.cpu.arch == .x86_64) try testing.expect(bytes.len < 5 * 4096);
                }
            }
            var has_pie_flag = false;
            for (0..phnum) |index| {
                const at = phoff + index * phsize;
                const kind = std.mem.readInt(u32, bytes[at..][0..4], .little);
                try testing.expect(kind != 3); // No PT_INTERP
                if (kind == 1 and size_build and default_platform and builtin.cpu.arch == .x86_64) {
                    // No zero-file-size LOAD starting mid-page (Rosetta, #9571).
                    const offset = std.mem.readInt(u64, bytes[at + 8 ..][0..8], .little);
                    const filesz = std.mem.readInt(u64, bytes[at + 32 ..][0..8], .little);
                    try testing.expect(filesz != 0 or offset % 4096 == 0);
                }
                if (kind == 2) { // PT_DYNAMIC
                    const offset: usize = @intCast(std.mem.readInt(u64, bytes[at + 8 ..][0..8], .little));
                    const size: usize = @intCast(std.mem.readInt(u64, bytes[at + 32 ..][0..8], .little));
                    var pos = offset;
                    while (pos < offset + size) : (pos += 16) {
                        const tag = std.mem.readInt(u64, bytes[pos..][0..8], .little);
                        if (tag == 0) break;
                        try testing.expect(tag != 1 and tag != 22); // No DT_NEEDED or DT_TEXTREL
                        if (tag == 0x6ffffffb) has_pie_flag = std.mem.readInt(u64, bytes[pos + 8 ..][0..8], .little) & 0x08000000 != 0;
                    }
                }
            }
            try testing.expect(has_pie_flag);
            const run = try util.runChildWithTimeout(io, allocator, &.{output}, .{ .max_output_bytes = 1024 * 1024 });
            defer allocator.free(run.stdout);
            defer allocator.free(run.stderr);
            try testing.expectEqual(std.process.Child.Term{ .exited = 0 }, run.term);
            try testing.expectEqualStrings(if (default_platform) "PIE" else "b\n", run.stdout);
            try testing.expectEqualStrings("", run.stderr);
        }
    }
}

test "Linux size debug keeps symbols and captured argv but not an optimized-away hosted call" {
    if (builtin.os.tag != .linux or (builtin.cpu.arch != .x86_64 and builtin.cpu.arch != .aarch64)) return error.SkipZigTest;
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = util.tmpDir(io);
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "app.roc", .data =
        \\main! = |args| {
        \\    count = || args.len()
        \\    if count() != count() { echo!("unreachable") }
        \\    if count() == 2 { Ok({}) } else { Err(Exit(3)) }
        \\}
    });
    const source = try tmp.dir.realPathFileAlloc(io, "app.roc", allocator);
    defer allocator.free(source);
    const dir = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(dir);
    const output = try std.fs.path.join(allocator, &.{ dir, "program" });
    defer allocator.free(output);
    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output});
    defer allocator.free(output_arg);
    const build = try util.runRocCommand(io, allocator, &.{ "build", "--opt=size", "--specialize=yes", "--debug", output_arg, source });
    defer allocator.free(build.stdout);
    defer allocator.free(build.stderr);
    try util.checkTestSuccess(build);
    const bytes = try tmp.dir.readFileAlloc(io, "program", allocator, .unlimited);
    defer allocator.free(bytes);
    try testing.expect(std.mem.find(u8, bytes, ".symtab\x00") != null);
    try testing.expect(std.mem.find(u8, bytes, ".debug_info\x00") != null);
    try testing.expect(std.mem.find(u8, bytes, "roc_default_echo_line\x00") == null);
    const run = try util.runChildWithTimeout(io, allocator, &.{ output, "one", "two" }, .{ .max_output_bytes = 1024 * 1024 });
    defer allocator.free(run.stdout);
    defer allocator.free(run.stderr);
    try testing.expectEqual(std.process.Child.Term{ .exited = 0 }, run.term);
    try testing.expectEqualStrings("", run.stdout);
}

test "macOS and Windows executable builds retain ASLR flags and pointer fixups" {
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = util.tmpDir(testing.io);
    defer tmp.cleanup();
    // Runtime indexing keeps absolute pointers to long strings in the image:
    // testing only a header flag would miss a broken relocation table.
    try tmp.dir.writeFile(io, .{ .sub_path = "main.roc", .data =
        \\words = ["relocatable first long string", "relocatable second long string"]
        \\main! = |args| {
        \\    word = match words.get(List.len(args) % 2) {
        \\        Ok(value) => value
        \\        Err(_) => crash "invalid index"
        \\    }
        \\    echo!(word)
        \\    Ok({})
        \\}
    });
    const source = try tmp.dir.realPathFileAlloc(io, "main.roc", allocator);
    defer allocator.free(source);
    const dir = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(dir);
    const output = try std.fs.path.join(allocator, &.{ dir, "program.exe" });
    defer allocator.free(output);
    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output});
    defer allocator.free(output_arg);
    const TargetCase = struct { arg: []const u8, os: std.Target.Os.Tag, arch: std.Target.Cpu.Arch };
    const Mode = struct { opt: []const u8, strategy: []const u8 };
    for ([_]TargetCase{
        .{ .arg = "--target=x64mac", .os = .macos, .arch = .x86_64 },
        .{ .arg = "--target=arm64mac", .os = .macos, .arch = .aarch64 },
        .{ .arg = "--target=x64win", .os = .windows, .arch = .x86_64 },
        .{ .arg = "--target=arm64win", .os = .windows, .arch = .aarch64 },
        .{ .arg = "--target=x64mingw", .os = .windows, .arch = .x86_64 },
        .{ .arg = "--target=arm64mingw", .os = .windows, .arch = .aarch64 },
    }) |target| {
        for ([_]Mode{
            .{ .opt = "--opt=speed", .strategy = "--specialize=yes" },
            .{ .opt = "--opt=size", .strategy = "--specialize=yes" },
            .{ .opt = "--opt=dev", .strategy = "--specialize=yes" },
            .{ .opt = "--opt=dev", .strategy = "--specialize=no" },
        }) |mode| {
            const build = try util.runChildWithTimeout(io, allocator, &.{
                util.roc_binary_path, "build", target.arg, mode.opt, mode.strategy, output_arg, source,
            }, .{ .max_output_bytes = 10 * 1024 * 1024 });
            defer allocator.free(build.stdout);
            defer allocator.free(build.stderr);
            if (build.term != .exited or build.term.exited != 0) {
                std.debug.print("ASLR build {s} {s} {s}: {any}\n{s}\n{s}\n", .{ target.arg, mode.opt, mode.strategy, build.term, build.stdout, build.stderr });
                return error.TestUnexpectedResult;
            }
            const bytes = try tmp.dir.readFileAlloc(io, "program.exe", allocator, .unlimited);
            defer allocator.free(bytes);
            try expectNativeAddressRandomization(bytes, target.os);
            if (target.os == .macos) try expectMachoFunctionsUnwind(bytes, target.arch);
            if (builtin.os.tag == target.os and builtin.cpu.arch == target.arch) {
                const run = try util.runChildWithTimeout(io, allocator, &.{output}, .{ .max_output_bytes = 1024 * 1024 });
                defer allocator.free(run.stdout);
                defer allocator.free(run.stderr);
                try testing.expectEqual(std.process.Child.Term{ .exited = 0 }, run.term);
                try testing.expect(std.mem.eql(u8, run.stdout, "relocatable first long string") or
                    std.mem.eql(u8, run.stdout, "relocatable second long string"));
                try testing.expectEqualStrings("", run.stderr);
            }
        }
    }
}

test "macOS builds link the frameworks a platform bundles in its sysroot" {
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = util.tmpDir(testing.io);
    defer tmp.cleanup();

    // Framework names LLD would read as a response file and as an option,
    // one stub in each layout a framework bundle uses, and a header-only
    // framework, which has no stub to link.
    const Framework = struct { name: []const u8, symbol: []const u8, stub_dir: []const u8 };
    const frameworks = [_]Framework{
        .{ .name = "@Odd", .symbol = "_odd_value", .stub_dir = "platform/targets/macos-sysroot/System/Library/Frameworks/@Odd.framework" },
        .{ .name = "-Dash", .symbol = "_dash_value", .stub_dir = "platform/targets/macos-sysroot/System/Library/Frameworks/-Dash.framework/Versions/Current" },
    };
    for (frameworks) |framework| {
        try tmp.dir.createDirPath(io, framework.stub_dir);
        const stub_path = try std.fmt.allocPrint(allocator, "{s}/{s}.tbd", .{ framework.stub_dir, framework.name });
        defer allocator.free(stub_path);
        const stub = try std.fmt.allocPrint(allocator,
            \\--- !tapi-tbd
            \\tbd-version:     4
            \\targets:         [ x86_64-macos, arm64-macos ]
            \\install-name:    '/System/Library/Frameworks/{0s}.framework/Versions/A/{0s}'
            \\exports:
            \\  - targets:         [ x86_64-macos, arm64-macos ]
            \\    symbols:         [ {1s} ]
            \\...
            \\
        , .{ framework.name, framework.symbol });
        defer allocator.free(stub);
        try tmp.dir.writeFile(io, .{ .sub_path = stub_path, .data = stub });
    }
    try tmp.dir.createDirPath(io, "platform/targets/macos-sysroot/System/Library/Frameworks/Headers.framework/Headers");
    try tmp.dir.createDirPath(io, "platform/targets/macos-sysroot/usr/lib");
    try std.Io.Dir.cwd().copyFile("src/cli/darwin/usr/lib/libSystem.tbd", tmp.dir, "platform/targets/macos-sysroot/usr/lib/libSystem.tbd", io, .{});

    try tmp.dir.writeFile(io, .{ .sub_path = "platform/main.roc", .data =
        \\platform ""
        \\    requires {} { main : I64 -> I64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry_for_host }
        \\    targets: {
        \\        inputs_dir: "targets/",
        \\        x64mac: { inputs: ["host.o", app] },
        \\        arm64mac: { inputs: ["host.o", app] },
        \\    }
        \\
        \\entry_for_host : I64 -> I64
        \\entry_for_host = |n| main(n)
        \\
    });
    // The host calls into both frameworks, so the link fails unless both
    // stubs are linked.
    try tmp.dir.writeFile(io, .{ .sub_path = "host.c", .data =
        \\extern int odd_value(void);
        \\extern int dash_value(void);
        \\extern long long roc_entry(long long);
        \\void *roc_alloc(unsigned long length, unsigned long alignment) { (void)length; (void)alignment; return 0; }
        \\void roc_dealloc(void *ptr, unsigned long alignment) { (void)ptr; (void)alignment; }
        \\void *roc_realloc(void *ptr, unsigned long length, unsigned long alignment) { (void)ptr; (void)length; (void)alignment; return 0; }
        \\void roc_dbg(const char *bytes, unsigned long len) { (void)bytes; (void)len; }
        \\void roc_expect_failed(const char *bytes, unsigned long len) { (void)bytes; (void)len; }
        \\void roc_crashed(const char *bytes, unsigned long len) { (void)bytes; (void)len; }
        \\int main(void) { return (int)roc_entry(odd_value() + dash_value()); }
        \\
    });
    try tmp.dir.writeFile(io, .{ .sub_path = "app.roc", .data =
        \\app [main] { pf: platform "platform/main.roc" }
        \\
        \\main : I64 -> I64
        \\main = |n| n + 1
        \\
    });
    const dir = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(dir);
    const host_c = try std.fs.path.join(allocator, &.{ dir, "host.c" });
    defer allocator.free(host_c);
    const app = try std.fs.path.join(allocator, &.{ dir, "app.roc" });
    defer allocator.free(app);
    const output = try std.fs.path.join(allocator, &.{ dir, "program" });
    defer allocator.free(output);
    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output});
    defer allocator.free(output_arg);

    for ([_]struct { roc: []const u8, zig: []const u8 }{
        .{ .roc = "x64mac", .zig = "x86_64-macos" },
        .{ .roc = "arm64mac", .zig = "aarch64-macos" },
    }) |target| {
        const target_dir = try std.fmt.allocPrint(allocator, "platform/targets/{s}", .{target.roc});
        defer allocator.free(target_dir);
        try tmp.dir.createDirPath(io, target_dir);
        const host_o = try std.fs.path.join(allocator, &.{ dir, target_dir, "host.o" });
        defer allocator.free(host_o);
        const compile = try util.runChildWithTimeout(io, allocator, &.{ "zig", "cc", "-target", target.zig, "-O2", "-c", host_c, "-o", host_o }, .{ .max_output_bytes = 1024 * 1024 });
        defer allocator.free(compile.stdout);
        defer allocator.free(compile.stderr);
        if (compile.term != .exited or compile.term.exited != 0) {
            std.debug.print("host compile {s}: {any}\n{s}\n", .{ target.zig, compile.term, compile.stderr });
            return error.TestUnexpectedResult;
        }
        const target_arg = try std.fmt.allocPrint(allocator, "--target={s}", .{target.roc});
        defer allocator.free(target_arg);
        // The dev build links the host once and patches the app in; the
        // speed build links everything in one LLD run.
        for ([_][]const u8{ "--opt=dev", "--opt=speed" }) |opt| {
            const build = try util.runChildWithTimeout(io, allocator, &.{
                util.roc_binary_path, "build", "--no-cache", target_arg, opt, output_arg, app,
            }, .{ .max_output_bytes = 10 * 1024 * 1024 });
            defer allocator.free(build.stdout);
            defer allocator.free(build.stderr);
            if (build.term != .exited or build.term.exited != 0) {
                std.debug.print("sysroot build {s} {s}: {any}\n{s}\n{s}\n", .{ target.roc, opt, build.term, build.stdout, build.stderr });
                return error.TestUnexpectedResult;
            }
            const bytes = try tmp.dir.readFileAlloc(io, "program", allocator, .unlimited);
            defer allocator.free(bytes);
            try testing.expectEqual(@as(u32, 0xfeedfacf), std.mem.readInt(u32, bytes[0..4], .little));
            var loaded: [frameworks.len + 1]bool = @splat(false);
            var at: usize = 32;
            for (0..std.mem.readInt(u32, bytes[16..20], .little)) |_| {
                try testing.expect(at + 8 <= bytes.len);
                const cmd = std.mem.readInt(u32, bytes[at..][0..4], .little);
                const size = std.mem.readInt(u32, bytes[at + 4 ..][0..4], .little);
                try testing.expect(size >= 8 and at + size <= bytes.len);
                if (cmd == 0xc) { // LC_LOAD_DYLIB
                    const name_at = std.mem.readInt(u32, bytes[at + 8 ..][0..4], .little);
                    try testing.expect(name_at < size);
                    const name = std.mem.sliceTo(bytes[at + name_at .. at + size], 0);
                    for (frameworks, 0..) |framework, index| {
                        const install_name = try std.fmt.allocPrint(allocator, "/System/Library/Frameworks/{0s}.framework/Versions/A/{0s}", .{framework.name});
                        defer allocator.free(install_name);
                        if (std.mem.eql(u8, name, install_name)) loaded[index] = true;
                    }
                    if (std.mem.eql(u8, name, "/usr/lib/libSystem.B.dylib")) loaded[frameworks.len] = true;
                }
                at += size;
            }
            for (loaded) |found| try testing.expect(found);
        }
    }
}

fn expectNativeAddressRandomization(bytes: []const u8, os: std.Target.Os.Tag) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    try testing.expect(bytes.len >= 128);
    if (os == .windows) {
        const pe: usize = std.mem.readInt(u32, bytes[60..64], .little);
        try testing.expect(pe + 24 + 160 <= bytes.len);
        try testing.expectEqualStrings("PE\x00\x00", bytes[pe..][0..4]);
        const characteristics = std.mem.readInt(u16, bytes[pe + 22 ..][0..2], .little);
        try testing.expect(characteristics & 1 == 0); // IMAGE_FILE_RELOCS_STRIPPED
        const optional = bytes[pe + 24 ..];
        try testing.expectEqual(@as(u16, 0x20b), std.mem.readInt(u16, optional[0..2], .little));
        const dll_flags = std.mem.readInt(u16, optional[70..72], .little);
        try testing.expect(dll_flags & 0x60 == 0x60); // DYNAMIC_BASE | HIGH_ENTROPY_VA
        const relocations = optional[112 + 5 * 8 ..][0..8];
        try testing.expect(std.mem.readInt(u32, relocations[0..4], .little) != 0);
        try testing.expect(std.mem.readInt(u32, relocations[4..8], .little) != 0);
    } else {
        try testing.expectEqual(std.Target.Os.Tag.macos, os);
        try testing.expectEqual(@as(u32, 0xfeedfacf), std.mem.readInt(u32, bytes[0..4], .little));
        try testing.expectEqual(@as(u32, 2), std.mem.readInt(u32, bytes[12..16], .little)); // MH_EXECUTE
        try testing.expect(std.mem.readInt(u32, bytes[24..28], .little) & 0x200000 != 0); // MH_PIE
        const ncmds = std.mem.readInt(u32, bytes[16..20], .little);
        var at: usize = 32;
        var has_rebases = false;
        for (0..ncmds) |_| {
            try testing.expect(at + 8 <= bytes.len);
            const cmd = std.mem.readInt(u32, bytes[at..][0..4], .little);
            const size = std.mem.readInt(u32, bytes[at + 4 ..][0..4], .little);
            try testing.expect(size >= 8 and at + size <= bytes.len);
            // LC_DYLD_INFO[_ONLY] or LC_DYLD_CHAINED_FIXUPS.
            if (cmd == 0x22 or cmd == 0x80000022 or cmd == 0x80000034) {
                try testing.expect(size >= 16);
                has_rebases = has_rebases or std.mem.readInt(u32, bytes[at + 12 ..][0..4], .little) != 0;
            }
            at += size;
        }
        try testing.expect(has_rebases);
    }
}

/// Looks up every function of a Mach-O executable the way the system
/// unwinder does, through `__TEXT,__unwind_info`: each has an entry, and an
/// entry in DWARF mode names an FDE in `__TEXT,__eh_frame` that covers the
/// function. A fast dev link's app functions (`__ROC_TEXT,__text`) are all
/// in DWARF mode.
fn expectMachoFunctionsUnwind(bytes: []const u8, arch: std.Target.Cpu.Arch) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    const Section = struct { segment: []const u8, name: []const u8, addr: u64, size: u64, offset: u32 };
    var sections: [64]Section = undefined;
    var section_count: usize = 0;
    var text_vmaddr: ?u64 = null;
    var symtab: ?[3]u32 = null;
    const ncmds = std.mem.readInt(u32, bytes[16..20], .little);
    var at: usize = 32;
    for (0..ncmds) |_| {
        const cmd = std.mem.readInt(u32, bytes[at..][0..4], .little);
        const size = std.mem.readInt(u32, bytes[at + 4 ..][0..4], .little);
        if (cmd == 0x19) { // LC_SEGMENT_64
            const segment = std.mem.sliceTo(bytes[at + 8 ..][0..16], 0);
            if (std.mem.eql(u8, segment, "__TEXT")) text_vmaddr = std.mem.readInt(u64, bytes[at + 24 ..][0..8], .little);
            const nsects = std.mem.readInt(u32, bytes[at + 64 ..][0..4], .little);
            for (0..nsects) |index| {
                const header = at + 72 + 80 * index;
                try testing.expect(section_count < sections.len);
                sections[section_count] = .{
                    .name = std.mem.sliceTo(bytes[header..][0..16], 0),
                    .segment = std.mem.sliceTo(bytes[header + 16 ..][0..16], 0),
                    .addr = std.mem.readInt(u64, bytes[header + 32 ..][0..8], .little),
                    .size = std.mem.readInt(u64, bytes[header + 40 ..][0..8], .little),
                    .offset = std.mem.readInt(u32, bytes[header + 48 ..][0..4], .little),
                };
                section_count += 1;
            }
        } else if (cmd == 0x2) { // LC_SYMTAB
            symtab = .{
                std.mem.readInt(u32, bytes[at + 8 ..][0..4], .little),
                std.mem.readInt(u32, bytes[at + 12 ..][0..4], .little),
                std.mem.readInt(u32, bytes[at + 16 ..][0..4], .little),
            };
        }
        at += size;
    }
    const base = text_vmaddr orelse return error.TestUnexpectedResult;
    var unwind_info: ?Section = null;
    var eh_frame: ?Section = null;
    for (sections[0..section_count]) |section| {
        if (!std.mem.eql(u8, section.segment, "__TEXT")) continue;
        if (std.mem.eql(u8, section.name, "__unwind_info")) unwind_info = section;
        if (std.mem.eql(u8, section.name, "__eh_frame")) eh_frame = section;
    }
    const info = bytes[(unwind_info orelse return error.TestUnexpectedResult).offset..];
    const dwarf_mode: u32 = if (arch == .aarch64) 0x0300_0000 else 0x0400_0000;
    const read = struct {
        fn u32At(data: []const u8, offset: usize) u32 {
            return std.mem.readInt(u32, data[offset..][0..4], .little);
        }
        fn u16At(data: []const u8, offset: usize) u16 {
            return std.mem.readInt(u16, data[offset..][0..2], .little);
        }
    };
    const symoff, const nsyms, const stroff = symtab orelse return error.TestUnexpectedResult;
    var functions: usize = 0;
    for (0..nsyms) |index| {
        const entry = symoff + 16 * index;
        const kind = bytes[entry + 4];
        const nsect = bytes[entry + 5];
        if (kind & 0xe0 != 0 or kind & 0x0e != 0x0e or nsect == 0 or nsect > section_count) continue;
        const section = sections[nsect - 1];
        if (!std.mem.eql(u8, section.name, "__text")) continue;
        const app = std.mem.eql(u8, section.segment, "__ROC_TEXT");
        if (!app and !std.mem.eql(u8, section.segment, "__TEXT")) continue;
        const name = std.mem.sliceTo(bytes[stroff + read.u32At(bytes, entry) ..], 0);
        // Assembler-local labels are not functions, and the Mach-O header's
        // symbol names the start of the segment.
        if (name.len > 0 and (name[0] == 'l' or name[0] == 'L')) continue;
        if (std.mem.eql(u8, name, "__mh_execute_header")) continue;
        const address = std.mem.readInt(u64, bytes[entry + 8 ..][0..8], .little);
        const function: u32 = @intCast(address - base);
        functions += 1;

        const index_offset = read.u32At(info, 20);
        const index_count = read.u32At(info, 24);
        try testing.expect(index_count >= 2);
        try testing.expect(function >= read.u32At(info, index_offset));
        try testing.expect(function < read.u32At(info, index_offset + 12 * (index_count - 1)));
        var low: u32 = 0;
        var high: u32 = index_count - 1;
        while (high - low > 1) {
            const mid = low + (high - low) / 2;
            if (read.u32At(info, index_offset + 12 * mid) <= function) low = mid else high = mid;
        }
        const first = read.u32At(info, index_offset + 12 * low);
        const page = read.u32At(info, index_offset + 12 * low + 4);
        const entries = page + read.u16At(info, page + 4);
        const count = read.u16At(info, page + 6);
        var encoding: u32 = 0;
        switch (read.u32At(info, page)) {
            2 => for (0..count) |slot| { // UNWIND_SECOND_LEVEL_REGULAR
                if (read.u32At(info, entries + 8 * slot) > function) break;
                encoding = read.u32At(info, entries + 8 * slot + 4);
            },
            3 => { // UNWIND_SECOND_LEVEL_COMPRESSED
                const page_encodings = page + read.u16At(info, page + 8);
                const common_count = read.u32At(info, 8);
                for (0..count) |slot| {
                    const word = read.u32At(info, entries + 4 * slot);
                    if (first + (word & 0x00ff_ffff) > function) break;
                    const encoding_index = word >> 24;
                    encoding = if (encoding_index < common_count)
                        read.u32At(info, read.u32At(info, 4) + 4 * encoding_index)
                    else
                        read.u32At(info, page_encodings + 4 * (encoding_index - common_count));
                }
            },
            else => return error.TestUnexpectedResult,
        }
        if (encoding == 0) {
            std.debug.print("{s} at 0x{x} has no unwind entry\n", .{ name, address });
            return error.TestUnexpectedResult;
        }
        if (app) try testing.expectEqual(dwarf_mode, encoding & 0x0f00_0000);
        if (encoding & 0x0f00_0000 != dwarf_mode) continue;
        const eh = eh_frame orelse return error.TestUnexpectedResult;
        const fde = encoding & 0x00ff_ffff;
        try testing.expect(fde + 8 <= eh.size);
        const records = bytes[eh.offset..][0..@intCast(eh.size)];
        const cie = fde + 4 - read.u32At(records, fde + 4);
        const pointer_size = try fdePointerSize(records[cie..]);
        try testing.expect(fde + 8 + 2 * pointer_size <= eh.size);
        const distance: i64 = switch (pointer_size) {
            4 => std.mem.readInt(i32, records[fde + 8 ..][0..4], .little),
            else => std.mem.readInt(i64, records[fde + 8 ..][0..8], .little),
        };
        const pc_begin: u64 = @bitCast(@as(i64, @intCast(eh.addr + fde + 8)) + distance);
        const pc_range: u64 = switch (pointer_size) {
            4 => read.u32At(records, fde + 12),
            else => std.mem.readInt(u64, records[fde + 16 ..][0..8], .little),
        };
        try testing.expect(pc_begin <= address and address < pc_begin + pc_range);
    }
    try testing.expect(functions > 0);
}

/// The size of the PC-relative address and length of the FDEs that refer
/// to the CIE `cie` starts with: 4 for `DW_EH_PE_sdata4`, 8 for
/// `DW_EH_PE_absptr`, the encodings Mach-O links write.
fn fdePointerSize(cie: []const u8) error{TestUnexpectedResult}!u32 {
    if (cie.len < 9 or std.mem.readInt(u32, cie[4..8], .little) != 0) return error.TestUnexpectedResult;
    const augmentation = std.mem.sliceTo(cie[9..], 0);
    var at: usize = 9 + augmentation.len + 1;
    const skipLeb = struct {
        fn skip(data: []const u8, offset: *usize) error{TestUnexpectedResult}!void {
            while (true) {
                if (offset.* >= data.len) return error.TestUnexpectedResult;
                const byte = data[offset.*];
                offset.* += 1;
                if (byte & 0x80 == 0) return;
            }
        }
    }.skip;
    try skipLeb(cie, &at); // code alignment
    try skipLeb(cie, &at); // data alignment
    try skipLeb(cie, &at); // return address column
    if (augmentation.len == 0 or augmentation[0] != 'z') return error.TestUnexpectedResult;
    try skipLeb(cie, &at); // augmentation data length
    for (augmentation[1..]) |letter| {
        if (at >= cie.len) return error.TestUnexpectedResult;
        switch (letter) {
            'R' => return switch (cie[at] & 0x0f) {
                0x0b => 4,
                0x00 => 8,
                else => error.TestUnexpectedResult,
            },
            // The personality's encoding, then the personality, which
            // Mach-O links write as a 4-byte indirect PC-relative pointer.
            'P' => at += 5,
            'L' => at += 1,
            else => return error.TestUnexpectedResult,
        }
    }
    return error.TestUnexpectedResult;
}

fn expectStaticDataHostConstants(extra_args: []const []const u8) FxPlatformTestError!void {
    const allocator = testing.allocator;

    const run_result = try buildAndRunDevBackendApp(
        allocator,
        "test/static-data-host/app.roc",
        "static_data_host_test",
        inspectStaticDataHostBinary,
        extra_args,
    );
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    switch (run_result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("static data host test exited with code {}\n", .{code});
                std.debug.print("STDOUT: {s}\n", .{run_result.stdout});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.StaticDataHostTestFailed;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("static data host test terminated abnormally: {}\n", .{run_result.term});
            std.debug.print("STDOUT: {s}\n", .{run_result.stdout});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.StaticDataHostTestFailed;
        },
    }

    try testing.expectEqualStrings("", run_result.stdout);
    try testing.expectEqualStrings("static data host constants ok\n", run_result.stderr);
}

fn inspectStaticDataHostBinary(allocator: std.mem.Allocator, output_path: []const u8) FxPlatformTestError!void {
    const bytes = try std.Io.Dir.cwd().readFileAlloc(std.testing.io, output_path, allocator, .limited(256 * 1024 * 1024));
    defer allocator.free(bytes);

    const required = [_][]const u8{
        "literal readonly string longer than thirty bytes",
        "assembled readonly first string from comptime concat",
        "assembled readonly second string from comptime concat",
        "assembled readonly first string from comptime concat + assembled readonly second string from comptime concat",
        "final readonly string after comptime branch",
        "STATIC_SLICE_SOURCE:abcdefghijklmnopqrstuvwxyz0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ",
    };

    for (required) |needle| {
        if (std.mem.find(u8, bytes, needle) == null) {
            std.debug.print("compiled static-data-host binary is missing expected static string: {s}\n", .{needle});
            return error.StaticDataHostBinaryMissingString;
        }
    }

    const forbidden = [_][]const u8{
        "INTERMEDIATE_ONLY_LEFT_SHOULD_NOT_BE_EMITTED",
        "INTERMEDIATE_ONLY_RIGHT_SHOULD_NOT_BE_EMITTED",
        "unreachable readonly string after comptime branch",
    };

    for (forbidden) |needle| {
        if (std.mem.find(u8, bytes, needle) != null) {
            std.debug.print("compiled static-data-host binary contains comptime-only string: {s}\n", .{needle});
            return error.StaticDataHostBinaryContainsComptimeOnlyString;
        }
    }
}

/// Shared body for "roc test" tests that expect exactly 1 passing test.
fn testRocTestSinglePass(opt: []const u8, roc_file: []const u8) FxPlatformTestError!void {
    const allocator = testing.allocator;
    const run_result = try util.runRoc(std.testing.io, allocator, &.{ "test", opt }, roc_file);
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);
    try util.checkSuccess(run_result);
    try testing.expectStringStartsWith(run_result.stdout, "1 test passed in ");
    try testing.expectEqualStrings("", run_result.stderr);
}

test "fx platform expect with main (interpreter)" {
    try testRocTestSinglePass("--opt=interpreter", "test/fx/expect_with_main.roc");
}
test "fx platform expect with main (dev backend)" {
    try testRocTestSinglePass("--opt=dev", "test/fx/expect_with_main.roc");
}

test "fx platform expect with numeric literal (interpreter)" {
    try testRocTestSinglePass("--opt=interpreter", "test/fx/expect_with_literal.roc");
}
test "fx platform expect with numeric literal (dev backend)" {
    try testRocTestSinglePass("--opt=dev", "test/fx/expect_with_literal.roc");
}

test "fx platform byte-list file import finalizes bytes correctly" {
    // Repro for https://github.com/roc-lang/roc/issues/9866: importing a
    // source-relative file as List(U8) should produce a byte list with the
    // imported file length during compile-time finalization.
    try testRocTestSinglePass("--opt=dev", "test/fx/file_import_bytes_check_crash.roc");
}

test "roc test --opt=speed gives parallel test workers the full recursion stack budget" {
    // Repro for https://github.com/roc-lang/roc/issues/10844: the optimized
    // test runner executes expects on spawned worker threads, and those
    // workers must carry the same stack budget as the roc executable's own
    // recursion-capable thread (the 64 MiB `exe.stack_size` in build.zig).
    // The two expects in this module each recurse ~26 MiB deep at
    // `--opt=speed`, which fits that budget; running them must not crash the
    // compiler process. `--no-cache` keeps a previously cached green result
    // from masking the run, and two expects (rather than one) are what make
    // the runner spawn worker threads at all.
    const allocator = testing.allocator;
    const run_result = try util.runRoc(
        std.testing.io,
        allocator,
        &.{ "test", "--opt=speed", "--no-cache" },
        "test/fx/DeepStackParallel.roc",
    );
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);
    try util.checkSuccess(run_result);
    try testing.expectStringStartsWith(run_result.stdout, "All (2) tests passed in ");
}

test "fx platform match returning string" {
    // Tests that match expressions with string returns work correctly
    const allocator = testing.allocator;

    const result = try util.runRocTest(std.testing.io, allocator, "test/fx/match_str_return.roc", "1>0");
    defer allocator.free(result.stdout);
    defer allocator.free(result.stderr);

    try util.checkTestSuccess(result);
}

test "fx platform match with wildcard" {
    // Tests that wildcard patterns in match expressions work correctly
    const allocator = testing.allocator;

    const result = try util.runRocTest(std.testing.io, allocator, "test/fx/match_with_wildcard.roc", "1>0");
    defer allocator.free(result.stdout);
    defer allocator.free(result.stderr);

    try util.checkTestSuccess(result);
}

test "fx platform zst nested singleton shapes" {
    const allocator = testing.allocator;

    const spec = fx_test_specs.findByPath("test/fx/zst_nested_singleton_shapes.roc").?;
    const result = try util.runRocTest(std.testing.io, allocator, spec.roc_file, spec.io_spec);
    defer allocator.free(result.stdout);
    defer allocator.free(result.stderr);

    try util.checkTestSuccess(result);
}

test "fx platform wildcard match on open union (interpreter)" {
    // Tests that wildcard patterns on open tag unions work correctly.
    // Bug: When error propagates through open tag unions [Exit(I64), ..],
    // Err(_) wildcard match was returning 0 instead of the expected value 42.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/wildcard_match_open_union_bug.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Verify that the wildcard match worked correctly
    try testing.expect(std.mem.find(u8, run_result.stdout, "PASS: Wildcard match worked correctly") != null);
}

test "fx platform wildcard match on open union (dev backend)" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=dev"}, "test/fx/wildcard_match_open_union_bug.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Verify that the wildcard match worked correctly
    try testing.expect(std.mem.find(u8, run_result.stdout, "PASS: Wildcard match worked correctly") != null);
}

test "fx platform nested tag match in statement position (dev backend)" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=dev"}, "test/fx/nested_tag_match_stmt.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    try testing.expect(std.mem.find(u8, run_result.stdout, "PASS: statement-position nested tag match works") != null);
}

test "fx platform dbg missing return value (interpreter)" {
    const allocator = testing.allocator;

    // Run an app that uses dbg as the last expression in main!.
    // dbg is treated as a statement (side-effect only) when it's the final
    // expression in a block, so the block returns {} as expected by main!.
    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/dbg_missing_return.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Verify that the dbg output was printed
    try testing.expect(std.mem.find(u8, run_result.stderr, "this should work now") != null);
}

test "fx platform dbg missing return value (dev backend)" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=dev"}, "test/fx/dbg_missing_return.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Verify that the dbg output was printed
    try testing.expect(std.mem.find(u8, run_result.stderr, "this should work now") != null);
}

test "fx platform check unused state var reports correct errors" {
    const allocator = testing.allocator;

    // Run `roc check` on an app with unused variables and type annotations
    // This test checks that the compiler reports the correct errors and doesn't
    // produce extraneous unrelated errors from platform module resolution
    const run_result = try util.runRoc(std.testing.io, allocator, &.{"check"}, "test/fx/unused_state_var.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // The check should fail with errors
    switch (run_result.term) {
        .exited => |code| {
            if (code == 0) {
                std.debug.print("ERROR: roc check succeeded but we expected it to fail with errors\n", .{});
                return error.UnexpectedSuccess;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("Run terminated abnormally: {}\n", .{run_result.term});
            return error.RunFailed;
        },
    }

    const stderr = run_result.stderr;

    // Count occurrences of each error type
    var unused_variable_count: usize = 0;
    var module_not_found_count: usize = 0;
    var exposed_but_not_defined_count: usize = 0;

    var line_iter = std.mem.splitScalar(u8, stderr, '\n');
    while (line_iter.next()) |line| {
        if (std.mem.find(u8, line, "unused variable") != null) {
            unused_variable_count += 1;
        } else if (std.mem.find(u8, line, "module not found") != null) {
            module_not_found_count += 1;
        } else if (std.mem.find(u8, line, "exposed but not defined") != null) {
            exposed_but_not_defined_count += 1;
        }
    }

    // We expect exactly 2 UNUSED VARIABLE errors
    // We should NOT get MODULE NOT FOUND or EXPOSED BUT NOT DEFINED errors
    // (those were the extraneous errors this test was created to catch)
    //
    // Note: There are other errors (TYPE MISMATCH, NAME NOT IN SCOPE for main!,
    // COMPTIME CRASH) that are pre-existing bugs related to platform/app interaction
    // and should be fixed separately.
    var test_passed = true;

    if (unused_variable_count != 2) {
        std.debug.print("\n❌ UNUSED VARIABLE count mismatch: expected 2, got {d}\n", .{unused_variable_count});
        test_passed = false;
    }

    if (module_not_found_count != 0) {
        std.debug.print("❌ MODULE NOT FOUND (extraneous): expected 0, got {d}\n", .{module_not_found_count});
        test_passed = false;
    }

    if (exposed_but_not_defined_count != 0) {
        std.debug.print("❌ EXPOSED BUT NOT DEFINED (extraneous): expected 0, got {d}\n", .{exposed_but_not_defined_count});
        test_passed = false;
    }

    if (!test_passed) {
        std.debug.print("\n========== FULL ROC CHECK OUTPUT ==========\n", .{});
        std.debug.print("STDERR:\n{s}\n", .{stderr});
        std.debug.print("==========================================\n\n", .{});
        return error.ExtraneousErrorsFound;
    }
}

test "fx platform checked directly finds sibling modules" {
    // When checking a platform module directly (not through an app), sibling .roc
    // files in the same directory should be discovered automatically. This means
    // we should NOT get MODULE NOT FOUND errors for Stdout/Stderr/Stdin since
    // those files exist in the same directory as main.roc.
    const allocator = std.testing.allocator;

    // Check the platform module directly (not through an app)
    const run_result = try util.runRoc(std.testing.io, allocator, &.{"check"}, "test/fx/platform/main.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    const stderr = run_result.stderr;

    // Count MODULE NOT FOUND errors - we should get 0 since sibling modules are discovered
    var module_not_found_count: usize = 0;

    var line_iter = std.mem.splitScalar(u8, stderr, '\n');
    while (line_iter.next()) |line| {
        if (std.mem.find(u8, line, "module not found") != null) {
            module_not_found_count += 1;
        }
    }

    // When checking a platform directly, sibling modules should be discovered,
    // so we should NOT get MODULE NOT FOUND errors for valid imports.
    if (module_not_found_count != 0) {
        std.debug.print("\n❌ Expected 0 MODULE NOT FOUND errors (siblings should be discovered), got {d}\n", .{module_not_found_count});
        std.debug.print("\n========== FULL ROC CHECK OUTPUT ==========\n", .{});
        std.debug.print("STDERR:\n{s}\n", .{stderr});
        std.debug.print("==========================================\n\n", .{});
        return error.UnexpectedModuleNotFoundErrors;
    }
}

test "custom platform and package qualifiers work in default roc command" {
    // Regression test for package qualifier extraction and execution.
    // Apps can use any identifier for their platform/package qualifiers (e.g., "fx" instead of "pf").
    // The qualifier must be correctly extracted from the app header for module resolution.
    //
    // This test uses an app with:
    // - Platform qualifier "fx" (instead of default "pf") importing fx.Stdout
    // - Package qualifier "hlp" importing hlp.Helper from a sibling package
    //
    // Two bugs were fixed:
    // 1. Runtime-image publication hardcoded "pf." when registering platform modules
    // 2. Non-platform packages weren't loaded at all during IPC mode execution
    //
    // The test verifies the app runs correctly and produces expected output.
    //
    // See: https://github.com/roc-lang/roc/issues/9030
    const allocator = std.testing.allocator;

    // Run an app that uses custom qualifiers for both platform and package
    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/multi_qualifier.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // Check for name-not-in-scope errors which would indicate qualifier mismatch
    if (std.mem.find(u8, run_result.stderr, "name not in scope") != null) {
        std.debug.print("\n❌ Custom qualifiers not recognized\n", .{});
        std.debug.print("This indicates the qualifiers were not correctly extracted from the app header.\n", .{});
        std.debug.print("\n========== FULL OUTPUT ==========\n", .{});
        std.debug.print("STDOUT:\n{s}\n", .{run_result.stdout});
        std.debug.print("STDERR:\n{s}\n", .{run_result.stderr});
        std.debug.print("==================================\n\n", .{});
        return error.PackageQualifierNotRecognized;
    }

    // Check that the default roc command succeeded
    switch (run_result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("\n❌ Run with custom qualifiers failed with exit code {}\n", .{code});
                std.debug.print("STDOUT:\n{s}\n", .{run_result.stdout});
                std.debug.print("STDERR:\n{s}\n", .{run_result.stderr});
                return error.RunFailed;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("\n❌ Run terminated abnormally: {}\n", .{run_result.term});
            return error.AbnormalTermination;
        },
    }

    // Verify the expected output
    const expected_output = "Hello, World!";
    if (std.mem.find(u8, run_result.stdout, expected_output) == null) {
        std.debug.print("\n❌ Expected output not found\n", .{});
        std.debug.print("Expected: {s}\n", .{expected_output});
        std.debug.print("Got:\n{s}\n", .{run_result.stdout});
        return error.UnexpectedOutput;
    }
}

test "fx platform string interpolation type mismatch (interpreter)" {
    const allocator = testing.allocator;

    // Run an app that tries to interpolate a U8 (non-Str) type in a string.
    // This should fail with a type error because string interpolation only accepts Str.
    const run_result = try util.runRocCommand(std.testing.io, allocator, &.{
        "--opt=interpreter",
        "test/fx/num_method_call.roc",
    });
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkFailure(run_result);
    try testing.expectEqualStrings("", run_result.stdout);

    // Verify the error output contains proper diagnostic info
    // Should show TYPE MISMATCH error with the type information
    try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "U8") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "Str") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "1 error") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") != null);
}

test "fx platform string interpolation type mismatch (dev backend)" {
    const allocator = testing.allocator;

    // Run an app that tries to interpolate a U8 (non-Str) type in a string.
    // This should fail with a type error because string interpolation only accepts Str.
    const run_result = try util.runRocCommand(std.testing.io, allocator, &.{
        "--opt=dev",
        "test/fx/num_method_call.roc",
    });
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkFailure(run_result);
    try testing.expectEqualStrings("", run_result.stdout);

    // Verify the error output contains proper diagnostic info
    // Should show TYPE MISMATCH error with the type information
    try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "U8") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "Str") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "1 error") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") != null);
}

test "fx platform run from different cwd" {
    // Regression test: Running roc from a different current working directory
    // than the project root should still work. Previously this failed with
    // "error.InvalidAppPath" because the path resolution didn't handle
    // running from a subdirectory correctly.
    const allocator = testing.allocator;

    // Get absolute path to roc binary since we'll change cwd
    const roc_abs_path = try std.Io.Dir.cwd().realPathFileAlloc(std.testing.io, util.roc_binary_path, allocator);
    defer allocator.free(roc_abs_path);
    var env = try util.buildIsolatedTestEnvMap(std.testing.io, allocator, null);
    defer env.deinit(std.testing.io, allocator);

    // Run roc from the test/fx directory with a relative path to app.roc
    const run_result = try util.runChildWithTimeout(std.testing.io, allocator, &[_][]const u8{
        roc_abs_path,
        "app.roc",
    }, .{
        .cwd = "test/fx",
        .env_map = &env.env_map,
        .max_output_bytes = 10 * 1024 * 1024,
    });
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    switch (run_result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("Run failed with exit code {}\n", .{code});
                std.debug.print("STDOUT: {s}\n", .{run_result.stdout});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.RunFailed;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("Run terminated abnormally: {}\n", .{run_result.term});
            std.debug.print("STDOUT: {s}\n", .{run_result.stdout});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.RunFailed;
        },
    }

    // Verify stdout contains expected messages
    try testing.expect(std.mem.find(u8, run_result.stdout, "Hello from stdout!") != null);
}

/// Runs an app whose declared platform is an unreachable URL, with
/// `--replace-dep` pointing that URL at the local fx platform. Every dependency
/// in the graph is local, so the run must succeed without fetching anything.
/// Repro for https://github.com/roc-lang/roc/issues/12104
fn runWithReplacedUrlPlatform(opt_args: []const []const u8) FxPlatformTestError!void {
    const allocator = testing.allocator;

    // Nothing listens on the discard port, so any attempt to fetch this
    // bundle fails with a download error.
    const platform_url = "http://127.0.0.1:9/fx/0.0.1/AEjfyaMFFbh8FJrkkHJy68riVNPr3Qp6c6PawWQjBwMH.tar.zst";

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data = "app [main!] { pf: platform \"" ++ platform_url ++ "\" }\n\n" ++
            "import pf.Stdout\n\n" ++
            "main! = || {\n" ++
            "\tStdout.line!(\"replaced platform ok\")\n" ++
            "}\n",
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", allocator);
    defer allocator.free(app_path);

    const local_platform = try std.Io.Dir.cwd().realPathFileAlloc(std.testing.io, "test/fx/platform/main.roc", allocator);
    defer allocator.free(local_platform);

    const args = try std.mem.concat(allocator, []const u8, &.{
        &.{ "--replace-dep", platform_url, local_platform },
        opt_args,
        &.{app_path},
    });
    defer allocator.free(args);

    const run_result = try util.runRocCommand(std.testing.io, allocator, args);
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
    try testing.expectEqualStrings("replaced platform ok\n", run_result.stdout);
}

test "default roc command loads a --replace-dep platform instead of the declared URL" {
    try runWithReplacedUrlPlatform(&.{});
}

test "roc --opt=interpreter loads a --replace-dep platform instead of the declared URL" {
    try runWithReplacedUrlPlatform(&.{"--opt=interpreter"});
}

test "drop_prefix segfault regression" {
    // Regression test: Calling drop_prefix on a string literal and assigning
    // the result to an unused variable causes a segfault.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/drop_prefix_segfault.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
    try testing.expectEqualStrings("000000000000000000000000\n", run_result.stdout);
}

test "drop_prefix match use-after-free regression" {
    // Regression test: Calling drop_prefix on a string literal and using the
    // result in a match expression causes a use-after-free panic.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/drop_prefix_match_uaf.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Also check for panic messages in stderr that indicate use-after-free
    if (std.mem.find(u8, run_result.stderr, "panic") != null or
        std.mem.find(u8, run_result.stderr, "use-after-free") != null or
        std.mem.find(u8, run_result.stderr, "Invalid pointer") != null)
    {
        std.debug.print("Detected memory safety panic in stderr:\n{s}\n", .{run_result.stderr});
        return error.UseAfterFree;
    }
}

test "str seamless slice rc uses original allocation pointer" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=dev"}, "test/fx/str_seamless_slice_rc.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
    try testing.expectEqualStrings("abcdefghijklmnopqrstuvwxyz0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ\n", run_result.stdout);
    if (std.mem.find(u8, run_result.stderr, "[Roc Memory Info]") != null) {
        std.debug.print("Detected leaked allocation in seamless-slice RC regression:\n{s}\n", .{run_result.stderr});
        return error.SeamlessSliceRcLeak;
    }
}

test "multiline string split_on" {
    // Tests splitting a multiline string and iterating over the lines.
    // This is a regression test to ensure split_on works correctly with
    // multiline strings and doesn't cause memory issues.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/multiline_split_leak.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Verify the output contains lines from the multiline string
    try testing.expect(std.mem.find(u8, run_result.stdout, "This is a longer line number one") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "This is a longer line number two") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "L68") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "The last line is here") != null);
}

test "big string equality regression (interpreter)" {
    // Regression test: String literals of length >= 24 (big strings) must work
    // correctly in expect expressions. This tests the single-segment string
    // fast path in str_collect which previously caused use-after-free.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{ "test", "--opt=interpreter" }, "test/fx/big_string_equality.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Check for panic messages in stderr that indicate use-after-free
    if (std.mem.find(u8, run_result.stderr, "panic") != null or
        std.mem.find(u8, run_result.stderr, "use-after-free") != null or
        std.mem.find(u8, run_result.stderr, "Use-after-free") != null)
    {
        std.debug.print("Detected memory safety panic in stderr:\n{s}\n", .{run_result.stderr});
        return error.UseAfterFree;
    }
}

test "big string equality regression (dev backend)" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{ "test", "--opt=dev" }, "test/fx/big_string_equality.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    if (std.mem.find(u8, run_result.stderr, "panic") != null or
        std.mem.find(u8, run_result.stderr, "use-after-free") != null or
        std.mem.find(u8, run_result.stderr, "Use-after-free") != null)
    {
        std.debug.print("Detected memory safety panic in stderr:\n{s}\n", .{run_result.stderr});
        return error.UseAfterFree;
    }
}

test "fx platform expect with toplevel numeric (interpreter)" {
    const allocator = testing.allocator;

    // Run the app
    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/expect_with_toplevel_numeric.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    try testing.expect(std.mem.find(u8, run_result.stdout, "hello") != null);

    // Run `roc test` since this file has a top-level expect
    const test_result = try util.runRoc(std.testing.io, allocator, &.{ "test", "--opt=interpreter" }, "test/fx/expect_with_toplevel_numeric.roc");
    defer allocator.free(test_result.stdout);
    defer allocator.free(test_result.stderr);

    try util.checkSuccess(test_result);
}

test "fx platform expect with toplevel numeric (dev backend)" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=dev"}, "test/fx/expect_with_toplevel_numeric.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
    try testing.expect(std.mem.find(u8, run_result.stdout, "hello") != null);

    const test_result = try util.runRoc(std.testing.io, allocator, &.{ "test", "--opt=dev" }, "test/fx/expect_with_toplevel_numeric.roc");
    defer allocator.free(test_result.stdout);
    defer allocator.free(test_result.stderr);

    try util.checkSuccess(test_result);
}

// The platform requires `main! : () => {}` but test_type_mismatch.roc returns Str.
// This should be a type error.
test "fx platform test_type_mismatch" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/test_type_mismatch.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // This file is expected to fail compilation with a type mismatch error.
    switch (run_result.term) {
        .exited => |code| {
            if (code != 0) {
                // Expected to fail - check for type mismatch error message
                try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);
            } else {
                std.debug.print("Expected compilation error but succeeded\n", .{});
                return error.UnexpectedSuccess;
            }
        },
        .signal, .stopped, .unknown => {
            // Abnormal termination should also indicate error
            std.debug.print("Run terminated abnormally: {}\n", .{run_result.term});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);
        },
    }
}

test "fx platform issue8433" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/issue8433.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // This file is expected to fail compilation with a TYPE MISMATCH error
    // (number literal used where Str is expected in string interpolation)
    switch (run_result.term) {
        .exited => |code| {
            if (code != 0) {
                // Expected to fail - check for type mismatch error message
                try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);
            } else {
                std.debug.print("Expected compilation error but succeeded\n", .{});
                return error.UnexpectedSuccess;
            }
        },
        .signal, .stopped, .unknown => {
            // Abnormal termination should also indicate error
            std.debug.print("Run terminated abnormally: {}\n", .{run_result.term});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);
        },
    }
}

test "run executes until it reaches a checked error by default" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/run_allow_errors.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkFailure(run_result);
    try testing.expect(std.mem.find(u8, run_result.stderr, "name not in scope") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "Hello, World!") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") != null);
}

test "run aborts on parse errors by default" {
    // Parsing recovery has not produced executable checked input for this file.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/parse_error.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // Should fail with parse errors
    try util.checkFailure(run_result);

    // Should show the errors
    try testing.expect(std.mem.find(u8, run_result.stderr, "unexpected statement") != null);
}

test "run executes until it reaches a checked error in an explicit backend" {
    // TODO: remove Windows workaround once the shared LIR image path
    // handles crash-on-type-error consistently on Windows.
    const opt_flag: []const u8 = if (@import("builtin").os.tag == .windows) "--opt=interpreter" else "--opt=dev";
    const allocator = testing.allocator;

    const run_result = try util.runRocCommand(std.testing.io, allocator, &.{
        opt_flag,
        "test/fx/run_allow_errors.roc",
    });
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // Should still show the errors
    try testing.expect(std.mem.find(u8, run_result.stderr, "name not in scope") != null);

    try testing.expect(std.mem.find(u8, run_result.stdout, "Hello, World!") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") != null);
}

test "run crashes only when a branch with a checked type mismatch is taken" {
    // A mismatched `if` branch becomes a runtime error on its own: the
    // enclosing function keeps its annotated type, so the well-typed branch
    // runs normally and only the mismatched branch crashes.
    const allocator = testing.allocator;

    const run_result = try util.runRocCommand(std.testing.io, allocator, &.{
        "--opt=dev",
        "test/fx/erroneous_branch_not_taken.roc",
    });
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkFailure(run_result);
    try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);
    try testing.expectEqualStrings("checked: 2\n", run_result.stdout);
    try testing.expect(std.mem.find(u8, run_result.stderr, "Roc crashed:") != null);
}

test "run handles a checked type mismatch in function args" {
    // Regression test for https://github.com/roc-lang/roc/issues/9263
    // The dev backend crashed (SIGABRT) on code
    // where a type mismatch in a function argument caused the return type to
    // become an error type variable nested inside a function type.
    const allocator = testing.allocator;

    const run_result = try util.runRocCommand(std.testing.io, allocator, &.{
        "--opt=dev",
        "test/fx/allow_errors_type_mismatch.roc",
    });
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // Should report the type mismatch
    try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);

    // Must not crash with SIGABRT—the process should exit cleanly (or with
    // a runtime error exit code), not be killed by a signal.
    switch (run_result.term) {
        .exited => {},
        .signal => |sig| {
            std.debug.print("CRASH: process killed by signal {}\n", .{sig});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.TestUnexpectedResult;
        },
        .stopped, .unknown => {
            std.debug.print("Unexpected termination: {}\n", .{run_result.term});
            return error.TestUnexpectedResult;
        },
    }
}

test "run allows warnings without blocking execution" {
    // Tests that warnings don't block execution (they never should)
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/run_warning_only.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkFailure(run_result);

    // Should show the warning
    try testing.expect(std.mem.find(u8, run_result.stderr, "unused variable") != null);

    // Should produce output (runs successfully)
    try testing.expect(std.mem.find(u8, run_result.stdout, "Hello, World!") != null);
}

test "fx platform check warns for adjacent string pattern captures" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{ "check", "--no-cache" }, "test/fx/string_pattern_adjacent_capture_warning.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkFailure(run_result);
    try testing.expect(std.mem.find(u8, run_result.stderr, "unreachable pattern capture") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "0 error") != null);
}

test "fx platform run warns for adjacent string pattern captures without crashing" {
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--no-cache"}, "test/fx/string_pattern_adjacent_capture_warning.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkFailure(run_result);
    try testing.expect(std.mem.find(u8, run_result.stderr, "unreachable pattern capture") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "panic") == null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "Segmentation fault") == null);
}

test "fx platform method inspect on string" {
    // Tests that Str.inspect works correctly on a string value
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/test_method_inspect.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // Str.inspect now exists - this should succeed and output the inspected string
    try util.checkSuccess(run_result);

    // Should output the inspected string value
    try testing.expectEqualStrings("\"hello\"\n", run_result.stdout);
}

test "fx platform if-expression closure capture regression" {
    // Regression test: Variables bound inside an if-expression's block were
    // incorrectly being captured as free variables by the enclosing lambda,
    // causing a crash with "e_closure: failed to resolve capture value".
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/if-closure-capture.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
}

test "fx platform var with string interpolation segfault (interpreter)" {
    // Regression test: Using `var` variables with string interpolation causes segfault.
    // The code calls fnA! multiple times, each using var state variables, and
    // interpolates the results into strings.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/var_interp_segfault.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Verify the expected output
    try testing.expect(std.mem.find(u8, run_result.stdout, "A1: 1") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "A2: 1") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "A3: 1") != null);
}

test "fx platform var with string interpolation segfault (dev backend)" {
    // Regression test: same as the interpreter variant but using the dev backend.
    // Previously crashed with unresolved symbol panic in LirCodeGen.zig because
    // Stdout.line! (a hosted function) was passed directly to for_each!.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/var_interp_segfault.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Verify the expected output
    try testing.expect(std.mem.find(u8, run_result.stdout, "A1: 1") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "A2: 1") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "A3: 1") != null);
}

test "fx platform sublist method on inferred type" {
    // Regression test: Calling .sublist() method on a List(U8) from "".to_utf8()
    // causes a segfault when the variable doesn't have an explicit type annotation.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/sublist_method_segfault.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
}

test "fx platform repeating pattern segfault (interpreter)" {
    // Regression test: This test exposed a compiler bug where variables used multiple times
    // in consuming positions didn't get proper refcount handling. Specifically,
    // in `repeat_helper(acc.concat(list), list, n-1)`, the variable `list` is
    // passed to both concat (consuming) and to the recursive call (consuming).
    // The compiler must insert a copy/incref for the second use to avoid use-after-free.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/repeating_pattern_segfault.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
}

test "fx platform hosted function passed as argument to higher-order function" {
    // Regression test for https://github.com/roc-lang/roc/issues/9264
    // The dev backend panics with "unresolved symbol" when a hosted effectful
    // function (e.g. Stdout.line!) is passed directly as an argument to a
    // higher-order function (e.g. for_each!), instead of being wrapped in a lambda.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/hosted_fn_as_arg.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    try testing.expectEqualStrings("hello\n", run_result.stdout);
}

test "package consumes its app's exact platform API" {
    const allocator = testing.allocator;

    const run_result = try buildAndRunDevBackendApp(
        allocator,
        "test/fx/package_platform_dependency.roc",
        "package-platform-dependency",
        null,
        &.{},
    );
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    switch (run_result.term) {
        .exited => |code| if (code != 0) return error.UnexpectedExitCode,
        .signal, .stopped, .unknown => return error.UnexpectedTermination,
    }
    try testing.expectEqualStrings("Hello, Package!\n", run_result.stdout);
}

test "fx platform runtime stack overflow" {
    // Keep coverage for both paths:
    // 1. The normal interpreter path on the real runtime sample. The
    //    interpreter's call-depth guard exists only in Debug builds of the
    //    compiler (release builds never constrain evaluation depth; see
    //    design.md), so the guard's crash output can be asserted only when
    //    this suite and the roc binary it spawns are built in Debug mode.
    // 2. The compiled dev-backend host path via the FX host self-test hook.
    if (comptime builtin.mode == .debug) {
        try expectInterpreterRuntimeStackOverflow();
    }
    try expectDevRuntimeStackOverflow();
}

/// Shared body for the `roc test` stack-overflow recovery tests: two expects
/// overflow their stacks on parallel worker threads and two pass, and the
/// runner must report exactly that split as ordinary results with a clean
/// non-zero exit -- never a dead process.
fn expectTestStackOverflowsReportedAsFailures(opt: []const u8) FxPlatformTestError!void {
    const allocator = testing.allocator;
    const run_result = try util.runRoc(
        std.testing.io,
        allocator,
        &.{ "test", opt, "--no-cache" },
        "test/fx/StackOverflowTests.roc",
    );
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);
    errdefer std.debug.print("Stack-overflow test stdout:\n{s}\nstderr:\n{s}\n", .{ run_result.stdout, run_result.stderr });
    try util.checkFailure(run_result);
    try testing.expect(std.mem.find(u8, run_result.stderr, "2 passed") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "2 failed") != null);
    try testing.expect(std.mem.find(u8, run_result.stderr, "This Roc program overflowed its stack memory") != null);
}

test "roc test reports a stack overflow as that test's failure (dev backend)" {
    try expectTestStackOverflowsReportedAsFailures("--opt=dev");
}

test "roc test reports a stack overflow as that test's failure (llvm speed)" {
    try expectTestStackOverflowsReportedAsFailures("--opt=speed");
}

test "comptime stack overflow is a compile error, not a compiler crash" {
    const allocator = testing.allocator;
    const run_result = try util.runRoc(
        std.testing.io,
        allocator,
        &.{"check"},
        "test/fx/StackOverflowComptime.roc",
    );
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);
    errdefer std.debug.print("Stack-overflow test stdout:\n{s}\nstderr:\n{s}\n", .{ run_result.stdout, run_result.stderr });
    try util.checkFailure(run_result);
    const combined = [_][]const u8{ run_result.stdout, run_result.stderr };
    var saw_overflow_diagnostic = false;
    for (combined) |stream| {
        if (std.mem.find(u8, stream, "This Roc program overflowed its stack memory") != null) {
            saw_overflow_diagnostic = true;
        }
    }
    try testing.expect(saw_overflow_diagnostic);
}

test "fx platform runtime division by zero" {
    // The divisor is mutable in the Roc app, so this covers runtime execution
    // rather than compile-time finalization.
    try expectInterpreterRuntimeDivisionByZero();
    try expectDevRuntimeDivisionByZero();
}

test "fx platform inline expect fails as expected (interpreter)" {
    // Regression test: inline expect inside main! should fail via the
    // normal crash handler (Roc crashed: ...) instead of overflowing
    // the stack and triggering the stack overflow handler.
    const allocator = testing.allocator;
    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/issue8517.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // Expect a clean failure (non-zero exit code, no signal)
    try util.checkFailure(run_result);

    const stderr = run_result.stderr;

    // The platform receives failed expectations through the expect-failed host
    // callback, not through the crash callback.
    try testing.expect(std.mem.find(u8, stderr, "Expect failed: expect failed") != null);
}

test "fx platform inline expect fails as expected (dev backend)" {
    // Regression test: inline expect inside main! must be evaluated by the
    // dev backend and fail via the expect-failed host callback, matching the
    // interpreter's behavior.
    const allocator = testing.allocator;
    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=dev"}, "test/fx/issue8517.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // Expect a clean failure (non-zero exit code, no signal)
    try util.checkFailure(run_result);

    const stderr = run_result.stderr;

    // The platform receives failed expectations through the expect-failed host
    // callback, not through the crash callback.
    try testing.expect(std.mem.find(u8, stderr, "Expect failed: expect failed") != null);
}

test "fx platform inline expect succeeds as expected" {
    const allocator = testing.allocator;

    const result = try util.runRocTest(std.testing.io, allocator, "test/fx/inline_expect_pass.roc", "1>All good.");
    defer allocator.free(result.stdout);
    defer allocator.free(result.stderr);

    try util.checkTestSuccess(result);
}

test "fx platform inline expect fails in dev backend binary" {
    // Regression test for #9261: the dev backend (object file compilation) must
    // evaluate inline expect expressions. Previously, lowered `s_expect`
    // statements did not wrap the condition in an .expect node, causing the dev
    // backend to silently skip the assertion.
    const allocator = testing.allocator;

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();
    const tmp_path = try tmp_dir.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(tmp_path);
    const output_path = try std.fs.path.join(allocator, &.{ tmp_path, "issue8517" });
    defer allocator.free(output_path);
    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output_path});
    defer allocator.free(output_arg);

    // Build with dev backend to produce a native binary
    const build_result = try util.runRoc(std.testing.io, allocator, &.{ "build", "--opt=dev", output_arg }, "test/fx/issue8517.roc");
    defer allocator.free(build_result.stdout);
    defer allocator.free(build_result.stderr);
    try util.checkSuccess(build_result);

    // Run the built binary
    const run_result = try util.runChildWithTimeout(std.testing.io, allocator, &[_][]const u8{output_path}, .{
        .max_output_bytes = 10 * 1024 * 1024,
    });
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // Should exit with non-zero code (expect failure)
    switch (run_result.term) {
        .exited => |code| {
            if (code == 0) {
                std.debug.print("ERROR: dev backend binary exited with 0 but expect 1 == 2 should fail\n", .{});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.UnexpectedSuccess;
            }
        },
        .signal => |sig| {
            std.debug.print("ERROR: dev backend binary crashed with signal {} instead of clean expect failure\n", .{sig});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.SegFault;
        },
        .stopped, .unknown => {
            std.debug.print("ERROR: dev backend binary terminated abnormally: {}\n", .{run_result.term});
            return error.RunFailed;
        },
    }

    // Should report the failing inline expect via roc_expect_failed
    try testing.expect(std.mem.find(u8, run_result.stderr, "Expect failed") != null);
}

test "fx platform index out of bounds in instantiate regression" {
    // Regression test: A specific combination of features causes an index out of bounds
    // panic in the type instantiation code (instantiate.zig:344). The panic occurs during
    // type checking when instantiating a tag union type.
    //
    // The crash requires:
    // - A value alias (day_input = demo_input)
    // - A print! function using split_on().for_each!()
    // - Two similar effectful functions (part1!, part2!) with:
    //   - for loop over input.trim().split_on()
    //   - print! call inside the for loop
    //   - parse_range call with ? operator
    //   - while loop calling a function with sublist()
    // - has_repeating_pattern using slice->repeat(n // $d) with mutable var $d
    // - String interpolation calling part2!
    //
    // The bug manifests as: panic: index out of bounds: index 2863311530, len 1035
    // The index 0xAAAAAAAA suggests uninitialized/corrupted memory.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"--opt=interpreter"}, "test/fx/index_oob_instantiate.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // The compiler should not panic/crash. Once the bug is fixed, this test will pass.
    // Currently it fails with a panic in instantiate.zig.
    try util.checkSuccess(run_result);
}

test "fx platform index out of bounds in instantiate regression (dev backend)" {
    // Regression test: same scenario as the interpreter variant above, but using
    // the dev (native) backend. Previously panicked with:
    //   generateCall: unexpected lookup callee after backend peeling deletion
    // because hosted functions (e.g. Stdout.line!) were not tracked in lambda
    // sets, so passing them as callbacks to higher-order functions like
    // for_each! produced unresolvable lookup callees in the code generator.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/index_oob_instantiate.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
}

test "fx platform fold_rev static dispatch regression" {
    // Regression test: Calling fold_rev with static dispatch (method syntax) panics,
    // but calling it qualified as List.fold_rev(...) works fine.
    //
    // The panic occurs with: [1].fold_rev([], |elem, acc| acc.append(elem))
    // But this works: List.fold_rev([1], [], |elem, acc| acc.append(elem))
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/fold_rev_static_dispatch.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);

    // Verify the expected output
    try testing.expect(std.mem.find(u8, run_result.stdout, "Start reverse") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "Reversed: 3 elements") != null);
    try testing.expect(std.mem.find(u8, run_result.stdout, "Done") != null);
}

test "fx platform invalid nested where-clause static dispatch fails in check" {
    // Regression test for #9657: the types this where-clause constrains never
    // resolve to concrete types, and the default chosen for them lacks the
    // required methods, so check must reject the contract before post-check
    // lowering, reporting the type as one that never resolved.
    const allocator = testing.allocator;

    var env = try util.buildIsolatedTestEnvMap(std.testing.io, allocator, null);
    defer env.deinit(std.testing.io, allocator);

    const check_result = try util.runChildWithTimeout(std.testing.io, allocator, &[_][]const u8{
        util.roc_binary_path,
        "check",
        "--no-cache",
        "test/fx/nested_static_dispatch_where_repro.roc",
    }, .{
        .env_map = &env.env_map,
        .max_output_bytes = 10 * 1024 * 1024,
    });
    defer allocator.free(check_result.stdout);
    defer allocator.free(check_result.stderr);

    try util.checkFailure(.{
        .stdout = check_result.stdout,
        .stderr = check_result.stderr,
        .term = check_result.term,
    });
    try testing.expect(std.mem.find(u8, check_result.stderr, "never resolved to a") != null);
    try testing.expect(std.mem.find(u8, check_result.stderr, "postcheck invariant violated") == null);
}

test "fx platform valid nested where-clause static dispatch builds" {
    // A generic function returning a nested local function must carry enough
    // checked where-clause dispatch evidence to build when the contract is valid.
    const allocator = testing.allocator;

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();

    const tmp_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_path);

    const output_path = try std.fs.path.join(allocator, &.{ tmp_path, "nested-static-dispatch" });
    defer allocator.free(output_path);

    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output_path});
    defer allocator.free(output_arg);

    var env = try util.buildIsolatedTestEnvMap(std.testing.io, allocator, null);
    defer env.deinit(std.testing.io, allocator);

    const build_result = try util.runChildWithTimeout(std.testing.io, allocator, &[_][]const u8{
        util.roc_binary_path,
        "build",
        "--opt=dev",
        "--debug",
        "--no-cache",
        output_arg,
        "test/fx/nested_static_dispatch_where_valid.roc",
    }, .{
        .env_map = &env.env_map,
        .max_output_bytes = 10 * 1024 * 1024,
    });
    defer allocator.free(build_result.stdout);
    defer allocator.free(build_result.stderr);

    try util.checkSuccess(.{
        .stdout = build_result.stdout,
        .stderr = build_result.stderr,
        .term = build_result.term,
    });
    try testing.expect(std.mem.find(u8, build_result.stderr, "postcheck invariant violated") == null);
}

test "fx platform divergent if with all crash branches does not hit postcheck invariant" {
    const allocator = testing.allocator;

    var env = try util.buildIsolatedTestEnvMap(std.testing.io, allocator, null);
    defer env.deinit(std.testing.io, allocator);

    const build_result = try util.runChildWithTimeout(std.testing.io, allocator, &[_][]const u8{
        util.roc_binary_path,
        "build",
        "--no-cache",
        "test/fx/divergent_if_all_branches_crash_repro.roc",
    }, .{
        .env_map = &env.env_map,
        .max_output_bytes = 10 * 1024 * 1024,
    });
    defer allocator.free(build_result.stdout);
    defer allocator.free(build_result.stderr);

    const did_abort = switch (build_result.term) {
        .exited => |code| code == 134,
        .signal => true,
        .stopped, .unknown => true,
    };
    try testing.expect(!did_abort);
    try testing.expect(std.mem.find(u8, build_result.stderr, "postcheck invariant violated") == null);
    try testing.expect(std.mem.find(u8, build_result.stderr, "panic") == null);
}

test "external platform memory alignment regression" {
    // Regression test for https://github.com/roc-lang/roc/issues/8946
    // aoc_day2.roc combines mutable variables, for loops, and closures
    // (.contains/.append/.fold), and must run to completion without crashing.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/aoc_day2.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    try util.checkSuccess(run_result);
}

test "fx platform issue8826 app vs platform type mismatch" {
    // Regression test for https://github.com/roc-lang/roc/issues/8826
    // The bug was that `roc check` reported "No errors found" when the app's main!
    // signature didn't match the platform's requires. This happened because
    // The root semantic-data lookup used to return the wrong module (the first one added rather
    // than the actual root module set in buildRoot).
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"check"}, "test/fx/issue8826_minimal.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // This file is expected to fail with a TYPE MISMATCH error because:
    // - App has: main! : List(Str) => Try({}, [Exit(I32)])
    // - Platform requires: main! : () => {}
    switch (run_result.term) {
        .exited => |code| {
            if (code != 0) {
                // Expected to fail - check for type mismatch error message
                try testing.expect(std.mem.find(u8, run_result.stderr, "type mismatch") != null);
            } else {
                std.debug.print("Expected type mismatch error but roc check succeeded\n", .{});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.UnexpectedSuccess;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("Run terminated abnormally: {}\n", .{run_result.term});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.RunTerminatedAbnormally;
        },
    }
}

test "fx platform issue8826 large file type checking" {
    // Regression test for https://github.com/roc-lang/roc/issues/8826
    // The bug was that running `roc <file>` on a large parser/tokenizer file
    // would silently exit with code 1 and no output. This was caused by:
    // 1. The type checker using SharedMemoryAllocator for working memory, which
    //    is a bump allocator that can't free/resize, causing OOM on large files
    // 2. The error handler not printing any message before exiting
    //
    // The fix uses ctx.gpa (real allocator) for type checker working memory,
    // and increased shared memory size to handle worst-case fragmentation.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{}, "test/fx/issue8826_full.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // This file has type errors, so it should fail with a non-zero exit code
    // The important thing is that it should NOT silently exit - it should
    // print error messages to stderr
    try util.checkFailure(run_result);

    // Verify error messages are printed (not silent exit)
    // The file has mutually recursive type aliases, type mismatches, etc.
    // On Windows, we may hit OOM due to shared memory limits, which should
    // still print an error message (just not the type error message).
    const has_type_error = std.mem.find(u8, run_result.stderr, "type mismatch") != null or
        std.mem.find(u8, run_result.stderr, "mutually recursive type aliases") != null or
        std.mem.find(u8, run_result.stderr, "undeclared type") != null;
    const has_oom_error = std.mem.find(u8, run_result.stderr, "Out of memory") != null;

    if (!has_type_error and !has_oom_error) {
        std.debug.print("Expected type error or OOM output but got:\n", .{});
        std.debug.print("STDERR: {s}\n", .{run_result.stderr});
        return error.ExpectedTypeErrors;
    }
}

test "fx platform issue8943 error message memory corruption" {
    // Regression test for https://github.com/roc-lang/roc/issues/8943
    // The bug was that error messages would display corrupted/garbled text
    // for both the filename and crash message when using the ? operator on
    // a non-Try type.
    //
    // The root cause was:
    // 1. Compile-time evaluation cleanup freed crash messages before reports were built
    // 2. addSourceCodeWithUnderlines didn't dupe the filename from SourceCodeDisplayRegion
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{"check"}, "test/fx/issue8943.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // This file is expected to fail during checking before post-check
    // compile-time evaluation can run. Regression coverage here is about error
    // report memory ownership, not preserving an obsolete later-stage crash.
    try util.checkFailure(run_result);

    // Check that the TYPE MISMATCH error is present
    const has_try_type_error = std.mem.find(u8, run_result.stderr, "type mismatch") != null;
    if (!has_try_type_error) {
        std.debug.print("Expected 'TYPE MISMATCH' error but got:\n", .{});
        std.debug.print("STDERR: {s}\n", .{run_result.stderr});
        return error.ExpectedTryTypeError;
    }

    // The invalid top-level `?` must not escape checking and become a
    // post-check compile-time crash.
    const has_comptime_crash = std.mem.find(u8, run_result.stderr, "compile time crash") != null;
    if (has_comptime_crash) {
        std.debug.print("Unexpected 'COMPTIME CRASH' after checking reported the invalid `?` expression:\n", .{});
        std.debug.print("STDERR: {s}\n", .{run_result.stderr});
        return error.UnexpectedComptimeCrash;
    }

    // The key check: verify no memory corruption in error messages
    // Count how many times the filename appears - it should appear at least twice
    // (once in each error's source region). The bug causes the first one to be garbled.
    var filename_count: usize = 0;
    var search_start: usize = 0;
    while (std.mem.findPos(u8, run_result.stderr, search_start, "issue8943.roc")) |pos| {
        filename_count += 1;
        search_start = pos + 1;
    }

    // We expect at least 2 occurrences from source regions plus one more at
    // the summary at the end.
    if (filename_count < 3) {
        std.debug.print("Error output appears corrupted - filename 'issue8943.roc' found only {d} times (expected at least 3):\n", .{filename_count});
        std.debug.print("STDERR: {s}\n", .{run_result.stderr});
        return error.CorruptedErrorOutput;
    }

    // Check for garbled/non-printable characters that indicate memory corruption
    // The replacement character (U+FFFD = 0xEF 0xBF 0xBD in UTF-8) or high bytes often appear in corruption
    for (run_result.stderr) |byte| {
        // Check for bytes that shouldn't appear in normal error output
        // Valid output should be ASCII printable characters, newlines, tabs, or ANSI escape sequences
        if (byte >= 0x80) {
            // This could be valid UTF-8 or ANSI escapes, skip for now
            continue;
        }
        if (byte < 0x20 and byte != '\n' and byte != '\r' and byte != '\t' and byte != 0x1B) {
            std.debug.print("Error output contains corrupted byte 0x{x:0>2} at position in stderr:\n", .{byte});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.CorruptedErrorOutput;
        }
    }

    // Also check that the crash message contains readable text, not garbled bytes
    // A valid crash message should contain "Try" since that's what the error is about
    const has_readable_crash_msg = std.mem.find(u8, run_result.stderr, "Try") != null;
    if (!has_readable_crash_msg) {
        std.debug.print("Crash message appears corrupted - expected 'Try' not found:\n", .{});
        std.debug.print("STDERR: {s}\n", .{run_result.stderr});
        return error.CorruptedCrashMessage;
    }
}

test "fx platform issue9118 try operator on tuple in type method (interpreter)" {
    // Regression test for https://github.com/roc-lang/roc/issues/9118
    // The bug was that using the ? operator on a tuple (instead of a Try type)
    // inside a type method would cause a segfault in the interpreter.
    // The ? operator expects a Try type [Ok(a), Err(e)] but was given a tuple.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{ "test", "--opt=interpreter" }, "test/fx/for_var_in_type_method.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // This file is expected to fail with a TYPE MISMATCH error because
    // the ? operator is used on a tuple (Value, [Ok, Err(Str)]) instead of
    // a Try type [Ok(Value), Err(Str)].
    // The important thing is that it should NOT segfault - it should report
    // the type error gracefully.

    switch (run_result.term) {
        .exited => |code| {
            if (code == 0) {
                std.debug.print("Expected type error but test succeeded\n", .{});
                return error.UnexpectedSuccess;
            }
            // Expected to fail - check for type mismatch error message
            const has_type_error = std.mem.find(u8, run_result.stderr, "type mismatch") != null;
            if (!has_type_error) {
                std.debug.print("Expected 'TYPE MISMATCH' error but got:\n", .{});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.ExpectedTypeError;
            }
            // Verify it mentions the ? operator and Try type
            const mentions_try = std.mem.find(u8, run_result.stderr, "Try") != null;
            if (!mentions_try) {
                std.debug.print("Expected error to mention 'Try' type but got:\n", .{});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.ExpectedTryMention;
            }
        },
        .signal => |sig| {
            // This is the bug we're testing for - it should NOT crash with a signal
            std.debug.print("CRITICAL: Test crashed with signal {} (this is the bug we're testing for)\n", .{sig});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.Segfault;
        },
        .stopped, .unknown => {
            std.debug.print("Run terminated abnormally: {}\n", .{run_result.term});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.RunTerminatedAbnormally;
        },
    }
}

test "fx platform issue9118 try operator on tuple in type method (dev backend)" {
    // Regression test for https://github.com/roc-lang/roc/issues/9118
    // The bug was that using the ? operator on a tuple (instead of a Try type)
    // inside a type method would cause a crash in the dev backend.
    // The ? operator expects a Try type [Ok(a), Err(e)] but was given a tuple.
    const allocator = testing.allocator;

    const run_result = try util.runRoc(std.testing.io, allocator, &.{ "test", "--opt=dev" }, "test/fx/for_var_in_type_method.roc");
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);

    // This file is expected to fail with a TYPE MISMATCH error because
    // the ? operator is used on a tuple (Value, [Ok, Err(Str)]) instead of
    // a Try type [Ok(Value), Err(Str)].
    // The important thing is that it should NOT crash - it should report
    // the type error gracefully.

    switch (run_result.term) {
        .exited => |code| {
            if (code == 0) {
                std.debug.print("Expected type error but test succeeded\n", .{});
                return error.UnexpectedSuccess;
            }
            // Expected to fail - check for type mismatch error message
            const has_type_error = std.mem.find(u8, run_result.stderr, "type mismatch") != null;
            if (!has_type_error) {
                std.debug.print("Expected 'TYPE MISMATCH' error but got:\n", .{});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.ExpectedTypeError;
            }
            // Verify it mentions the ? operator and Try type
            const mentions_try = std.mem.find(u8, run_result.stderr, "Try") != null;
            if (!mentions_try) {
                std.debug.print("Expected error to mention 'Try' type but got:\n", .{});
                std.debug.print("STDERR: {s}\n", .{run_result.stderr});
                return error.ExpectedTryMention;
            }
        },
        .signal => |sig| {
            // This is the bug we're testing for - it should NOT crash with a signal
            std.debug.print("CRITICAL: Test crashed with signal {} (this is the bug we're testing for)\n", .{sig});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.Segfault;
        },
        .stopped, .unknown => {
            std.debug.print("Run terminated abnormally: {}\n", .{run_result.term});
            std.debug.print("STDERR: {s}\n", .{run_result.stderr});
            return error.RunTerminatedAbnormally;
        },
    }
}

test "default app resolves a sibling type module imported with exposing" {
    const allocator = std.testing.allocator;

    // A headerless file with `main!` runs as a "default app": its source is
    // staged into a temp dir and compiled with a synthetic default platform,
    // while sibling imports resolve against the file's original directory. Here
    // the sibling `FooBar.roc` is a type module whose associated value `square`
    // is brought into scope via `exposing` and then called.
    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\import FooBar exposing [square]
        \\
        \\main! = |args| {
        \\    arg_count = List.len(args)
        \\    n = 12 + arg_count - arg_count
        \\    if square(n) == 144 {
        \\        Ok({})
        \\    } else {
        \\        Err(Exit(1))
        \\    }
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "FooBar.roc",
        .data =
        \\FooBar :: {}.{
        \\    square : U64 -> U64
        \\    square = |x| x * x
        \\}
        ,
    });

    const tmp_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_path);
    const main_path = try std.fs.path.join(allocator, &.{ tmp_path, "main.roc" });
    defer allocator.free(main_path);

    const result = try util.runRoc(std.testing.io, allocator, &.{"--opt=dev"}, main_path);
    defer allocator.free(result.stdout);
    defer allocator.free(result.stderr);

    switch (result.term) {
        .exited => |code| {
            if (code != 0) {
                std.debug.print("roc exited with code {}\nSTDOUT: {s}\nSTDERR: {s}\n", .{ code, result.stdout, result.stderr });
                return error.RunFailed;
            }
        },
        .signal, .stopped, .unknown => {
            std.debug.print("roc terminated abnormally: {}\nSTDERR: {s}\n", .{ result.term, result.stderr });
            return error.RunFailed;
        },
    }

    try testing.expectEqualStrings("", result.stdout);
}

test "slash-qualified imports resolve local, root, parent, nested, and package targets" {
    const allocator = testing.allocator;

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();
    const cache_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(cache_path);
    var cache_env = std.process.Environ.Map.init(allocator);
    defer cache_env.deinit();
    try cache_env.put("ROC_CACHE_DIR", cache_path);

    const first_check = try util.runRocWithEnv(
        std.testing.io,
        allocator,
        &.{"check"},
        "test/fx/directory_qualified_local_module/main.roc",
        &cache_env,
    );
    defer allocator.free(first_check.stdout);
    defer allocator.free(first_check.stderr);
    try util.checkSuccess(first_check);

    const cached_check = try util.runRocWithEnv(
        std.testing.io,
        allocator,
        &.{"check"},
        "test/fx/directory_qualified_local_module/main.roc",
        &cache_env,
    );
    defer allocator.free(cached_check.stdout);
    defer allocator.free(cached_check.stderr);
    try util.checkSuccess(cached_check);

    const app_result = try util.runRoc(
        std.testing.io,
        allocator,
        &.{"--opt=interpreter"},
        "test/fx/directory_qualified_local_module/main.roc",
    );
    defer allocator.free(app_result.stdout);
    defer allocator.free(app_result.stderr);
    try util.checkSuccess(app_result);
    try testing.expectEqualStrings("directory-qualified local module\n", app_result.stdout);

    const package_result = try util.runRoc(
        std.testing.io,
        allocator,
        &.{ "check", "--no-cache" },
        "test/fx/directory_qualified_local_module/package/main.roc",
    );
    defer allocator.free(package_result.stdout);
    defer allocator.free(package_result.stderr);
    try util.checkSuccess(package_result);

    const path_forms_result = try util.runRoc(
        std.testing.io,
        allocator,
        &.{ "check", "--no-cache" },
        "test/fx/import_paths/package/main.roc",
    );
    defer allocator.free(path_forms_result.stdout);
    defer allocator.free(path_forms_result.stderr);
    try util.checkSuccess(path_forms_result);

    const package_public_result = try util.runRoc(
        std.testing.io,
        allocator,
        &.{ "check", "--no-cache" },
        "test/fx/import_paths/consumer/main.roc",
    );
    defer allocator.free(package_public_result.stdout);
    defer allocator.free(package_public_result.stderr);
    try util.checkSuccess(package_public_result);
}

test "imports reject package-root escape and physical source aliases" {
    const allocator = testing.allocator;

    const private_result = try util.runRoc(
        std.testing.io,
        allocator,
        &.{ "check", "--no-cache" },
        "test/fx/import_paths/private_consumer/main.roc",
    );
    defer allocator.free(private_result.stdout);
    defer allocator.free(private_result.stderr);
    try util.checkFailure(private_result);
    try testing.expect(std.mem.find(u8, private_result.stderr, "package module is private") != null);

    var escape_tmp = util.tmpDir(testing.io);
    defer escape_tmp.cleanup();
    try escape_tmp.dir.createDir(std.testing.io, "pkg", .default_dir);
    try escape_tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "pkg/main.roc",
        .data =
        \\package [] {}
        \\
        \\import ../../Outside
        ,
    });
    const escape_root = try escape_tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(escape_root);
    const escape_main = try std.fs.path.join(allocator, &.{ escape_root, "pkg", "main.roc" });
    defer allocator.free(escape_main);
    const escape_result = try util.runRoc(std.testing.io, allocator, &.{ "check", "--no-cache" }, escape_main);
    defer allocator.free(escape_result.stdout);
    defer allocator.free(escape_result.stderr);
    try util.checkFailure(escape_result);
    try testing.expect(std.mem.find(u8, escape_result.stderr, "import escapes package root") != null);

    var case_tmp = util.tmpDir(testing.io);
    defer case_tmp.cleanup();
    try case_tmp.dir.createDir(std.testing.io, "Dir", .default_dir);
    try case_tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\package [] {}
        \\
        \\import dir/Hello
        ,
    });
    try case_tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "Dir/Hello.roc",
        .data = "Hello := []\n",
    });
    const case_root = try case_tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(case_root);
    const case_main = try std.fs.path.join(allocator, &.{ case_root, "main.roc" });
    defer allocator.free(case_main);
    const case_result = try util.runRoc(std.testing.io, allocator, &.{ "check", "--no-cache" }, case_main);
    defer allocator.free(case_result.stdout);
    defer allocator.free(case_result.stderr);
    try util.checkFailure(case_result);

    if (comptime @import("builtin").os.tag == .windows) return;

    var outside_tmp = util.tmpDir(testing.io);
    defer outside_tmp.cleanup();
    try outside_tmp.dir.createDir(std.testing.io, "pkg", .default_dir);
    try outside_tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "pkg/main.roc",
        .data =
        \\package [] {}
        \\
        \\import Escape
        ,
    });
    try outside_tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "Outside.roc",
        .data = "Outside := []\n",
    });
    outside_tmp.dir.symLink(std.testing.io, "../Outside.roc", "pkg/Escape.roc", .{}) catch return error.SkipZigTest;
    const outside_root = try outside_tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(outside_root);
    const outside_main = try std.fs.path.join(allocator, &.{ outside_root, "pkg", "main.roc" });
    defer allocator.free(outside_main);
    const outside_result = try util.runRoc(std.testing.io, allocator, &.{ "check", "--no-cache" }, outside_main);
    defer allocator.free(outside_result.stdout);
    defer allocator.free(outside_result.stderr);
    try util.checkFailure(outside_result);
    try testing.expect(std.mem.find(u8, outside_result.stderr, "resolves outside") != null);

    var alias_tmp = util.tmpDir(testing.io);
    defer alias_tmp.cleanup();
    try alias_tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\package [] {}
        \\
        \\import Real
        \\import Alias
        ,
    });
    try alias_tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "Real.roc",
        .data = "Real := []\n",
    });
    alias_tmp.dir.symLink(std.testing.io, "Real.roc", "Alias.roc", .{}) catch return error.SkipZigTest;
    const alias_root = try alias_tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(alias_root);
    const alias_main = try std.fs.path.join(allocator, &.{ alias_root, "main.roc" });
    defer allocator.free(alias_main);
    const alias_result = try util.runRoc(std.testing.io, allocator, &.{ "check", "--no-cache" }, alias_main);
    defer allocator.free(alias_result.stdout);
    defer allocator.free(alias_result.stderr);
    try util.checkFailure(alias_result);
    try testing.expect(std.mem.find(u8, alias_result.stderr, "import source alias") != null);
    try testing.expect(std.mem.find(u8, alias_result.stderr, "same source file") != null);

    var root_alias_tmp = util.tmpDir(testing.io);
    defer root_alias_tmp.cleanup();
    try root_alias_tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\package [] {}
        \\
        \\import MainAlias
        ,
    });
    root_alias_tmp.dir.symLink(std.testing.io, "main.roc", "MainAlias.roc", .{}) catch return error.SkipZigTest;
    const root_alias_root = try root_alias_tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(root_alias_root);
    const root_alias_main = try std.fs.path.join(allocator, &.{ root_alias_root, "main.roc" });
    defer allocator.free(root_alias_main);
    const root_alias_result = try util.runRoc(std.testing.io, allocator, &.{ "check", "--no-cache" }, root_alias_main);
    defer allocator.free(root_alias_result.stdout);
    defer allocator.free(root_alias_result.stderr);
    try util.checkFailure(root_alias_result);
    try testing.expect(std.mem.find(u8, root_alias_result.stderr, "import source alias") != null);
}

/// One `roc` invocation of a compile-time demand test app: its exit status,
/// its standard output, and which of the package's `dbg` observations it
/// reported.
const ComptimeDemandRun = struct {
    stdout: []const u8,
    base: bool,
    read_by_app_b: bool,
    never_read: bool,

    fn deinit(self: ComptimeDemandRun, allocator: std.mem.Allocator) void {
        allocator.free(self.stdout);
    }
};

fn runComptimeDemandApp(
    allocator: std.mem.Allocator,
    args: []const []const u8,
    app: []const u8,
    cache_env: *const std.process.Environ.Map,
) FxPlatformTestError!ComptimeDemandRun {
    const result = try util.runRocWithEnv(std.testing.io, allocator, args, app, cache_env);
    errdefer allocator.free(result.stdout);
    defer allocator.free(result.stderr);
    try util.checkSuccess(result);
    return .{
        .stdout = result.stdout,
        .base = std.mem.find(u8, result.stderr, "evaluating base") != null,
        .read_by_app_b = std.mem.find(u8, result.stderr, "evaluating read_by_app_b") != null,
        .never_read = std.mem.find(u8, result.stderr, "evaluating never_read") != null,
    };
}

test "a build evaluates every package constant, with or without a cache" {
    const allocator = testing.allocator;

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();
    const cache_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(cache_path);
    var cache_env = std.process.Environ.Map.init(allocator);
    defer cache_env.deinit();
    try cache_env.put("ROC_CACHE_DIR", cache_path);

    // Uncached, then a cold cache, then a warm one: every run evaluates (or
    // replays the observations of) every root, though app A reads only
    // `read_by_app_a`, whose value reads `base`.
    const invocations = [_][]const []const u8{ &.{"--no-cache"}, &.{}, &.{} };
    for (invocations) |args| {
        const run = try runComptimeDemandApp(allocator, args, "test/fx/comptime_demand_app_a.roc", &cache_env);
        defer run.deinit(allocator);
        try testing.expectEqualStrings("a: 42\n", run.stdout);
        try testing.expect(run.base);
        try testing.expect(run.read_by_app_b);
        try testing.expect(run.never_read);
    }
}

test "builds of different apps observe every constant of a package they share a cache for" {
    const allocator = testing.allocator;

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();
    const cache_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(cache_path);
    var cache_env = std.process.Environ.Map.init(allocator);
    defer cache_env.deinit();
    try cache_env.put("ROC_CACHE_DIR", cache_path);

    // App A caches the package with every root evaluated.
    {
        const run = try runComptimeDemandApp(allocator, &.{}, "test/fx/comptime_demand_app_a.roc", &cache_env);
        defer run.deinit(allocator);
        try testing.expectEqualStrings("a: 42\n", run.stdout);
    }
    // App B reads a different root of that cache entry, and replays them all.
    for (0..2) |_| {
        const run = try runComptimeDemandApp(allocator, &.{}, "test/fx/comptime_demand_app_b.roc", &cache_env);
        defer run.deinit(allocator);
        try testing.expectEqualStrings("b: 7\n", run.stdout);
        try testing.expect(run.read_by_app_b);
        try testing.expect(run.base);
        try testing.expect(run.never_read);
    }
    // App A replays them all as well.
    {
        const run = try runComptimeDemandApp(allocator, &.{}, "test/fx/comptime_demand_app_a.roc", &cache_env);
        defer run.deinit(allocator);
        try testing.expectEqualStrings("a: 42\n", run.stdout);
        try testing.expect(run.base);
        try testing.expect(run.read_by_app_b);
        try testing.expect(run.never_read);
    }
    // Checking observes the same roots.
    {
        const run = try runComptimeDemandApp(allocator, &.{"check"}, "test/fx/comptime_demand_app_a.roc", &cache_env);
        defer run.deinit(allocator);
        try testing.expect(run.base);
        try testing.expect(run.read_by_app_b);
        try testing.expect(run.never_read);
    }
}

// repro for https://github.com/roc-lang/roc/issues/12437
test "roc test passes against the object cache a roc check wrote" {
    const allocator = testing.allocator;

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();
    const cache_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(cache_path);
    var cache_env = std.process.Environ.Map.init(allocator);
    defer cache_env.deinit();
    try cache_env.put("ROC_CACHE_DIR", cache_path);

    // The app's parser combinator chain specializes package lambda-set
    // members at an app type. `roc test` must compile its own copy of each
    // one the cached entries `roc check` wrote call by identity.
    const check_result = try util.runRocWithEnv(
        std.testing.io,
        allocator,
        &.{"check"},
        "test/fx/check_then_test_served_callees.roc",
        &cache_env,
    );
    defer allocator.free(check_result.stdout);
    defer allocator.free(check_result.stderr);
    try util.checkSuccess(check_result);

    const test_result = try util.runRocWithEnv(
        std.testing.io,
        allocator,
        &.{"test"},
        "test/fx/check_then_test_served_callees.roc",
        &cache_env,
    );
    defer allocator.free(test_result.stdout);
    defer allocator.free(test_result.stderr);
    try util.checkSuccess(test_result);
    try testing.expect(std.mem.find(u8, test_result.stdout, "1 test passed") != null);
}

// repro for https://github.com/roc-lang/roc/issues/12693
test "roc build of an app succeeds against the cache a roc check of another app sharing its package wrote" {
    const allocator = testing.allocator;

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();
    const tmp_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_path);
    const cache_path = try std.fs.path.join(allocator, &.{ tmp_path, "roc-cache" });
    defer allocator.free(cache_path);
    try tmp_dir.dir.createDirPath(std.testing.io, "roc-cache");
    var cache_env = std.process.Environ.Map.init(allocator);
    defer cache_env.deinit();
    try cache_env.put("ROC_CACHE_DIR", cache_path);

    // Both apps import the same package. The first app's check stores the
    // package's compile-time constants `Form.submit` and the closure
    // `Form.adder`, whose capture is an `Api` nominal `Form` never mentions,
    // and the second app's build reuses those stored constants: it must
    // build and run exactly as it does from an empty cache.
    const check_result = try util.runRocWithEnv(
        std.testing.io,
        allocator,
        &.{"check"},
        "test/fx/issue_12693_check_first.roc",
        &cache_env,
    );
    defer allocator.free(check_result.stdout);
    defer allocator.free(check_result.stderr);
    try util.checkSuccess(check_result);

    const output_path = try std.fs.path.join(allocator, &.{ tmp_path, "app.bin" });
    defer allocator.free(output_path);
    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output_path});
    defer allocator.free(output_arg);
    const build_result = try util.runRocWithEnv(
        std.testing.io,
        allocator,
        &.{ "build", "--opt=dev", output_arg },
        "test/fx/issue_12693_build_second.roc",
        &cache_env,
    );
    defer allocator.free(build_result.stdout);
    defer allocator.free(build_result.stderr);
    try util.checkSuccess(build_result);

    const run_result = try util.runChildWithTimeout(std.testing.io, allocator, &.{output_path}, .{
        .max_output_bytes = 1024 * 1024,
    });
    defer allocator.free(run_result.stdout);
    defer allocator.free(run_result.stderr);
    switch (run_result.term) {
        .exited => |code| try testing.expectEqual(@as(u8, 0), code),
        .signal, .stopped, .unknown => return error.UnexpectedTermination,
    }
    try testing.expectEqualStrings("400 400\n", run_result.stdout);
}

/// Build a compile-time demand pack test app for the dev backend against the
/// object cache in `cache_env`, run it, and report its output and whether the
/// build observed `table`'s `dbg`.
fn buildAndRunComptimeDemandPackApp(
    allocator: std.mem.Allocator,
    tmp_path: []const u8,
    app: []const u8,
    no_cache: bool,
    cache_env: *const std.process.Environ.Map,
) FxPlatformTestError!ComptimeDemandRun {
    const output_path = try std.fs.path.join(allocator, &.{ tmp_path, "app.bin" });
    defer allocator.free(output_path);
    const output_arg = try std.fmt.allocPrint(allocator, "--output={s}", .{output_path});
    defer allocator.free(output_arg);
    const args: []const []const u8 = if (no_cache) &.{ "build", "--opt=dev", "--no-cache", output_arg } else &.{ "build", "--opt=dev", output_arg };
    const build_result = try util.runRocWithEnv(std.testing.io, allocator, args, app, cache_env);
    defer allocator.free(build_result.stdout);
    defer allocator.free(build_result.stderr);
    try util.checkSuccess(build_result);
    const run_result = try util.runChildWithTimeout(std.testing.io, allocator, &.{output_path}, .{
        .max_output_bytes = 1024 * 1024,
    });
    defer allocator.free(run_result.stderr);
    errdefer allocator.free(run_result.stdout);
    switch (run_result.term) {
        .exited => |code| if (code != 0) return error.UnexpectedExitCode,
        .signal, .stopped, .unknown => return error.UnexpectedTermination,
    }
    return .{
        .stdout = run_result.stdout,
        .base = std.mem.find(u8, build_result.stderr, "evaluating table") != null,
        .read_by_app_b = false,
        .never_read = false,
    };
}

test "an app linking an object-cache entry observes every compile-time root" {
    const allocator = testing.allocator;

    var tmp_dir = util.tmpDir(testing.io);
    defer tmp_dir.cleanup();
    const tmp_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_path);
    const cache_path = try std.fs.path.join(allocator, &.{ tmp_path, "roc-cache" });
    defer allocator.free(cache_path);
    try tmp_dir.dir.createDirPath(std.testing.io, "roc-cache");
    var cache_env = std.process.Environ.Map.init(allocator);
    defer cache_env.deinit();
    try cache_env.put("ROC_CACHE_DIR", cache_path);

    const Step = struct { app: []const u8, no_cache: bool, stdout: []const u8 };
    // `table` is read directly by one app and only through `Lib.sum_table`
    // by another, whose build may link `sum_table` from a pack an earlier
    // build wrote, and by neither in a third: every build evaluates or
    // replays it, whatever the cache holds.
    const steps = [_]Step{
        .{ .app = "test/fx/comptime_demand_pack_none.roc", .no_cache = false, .stdout = "a: 42\n" },
        .{ .app = "test/fx/comptime_demand_pack_via_fn.roc", .no_cache = false, .stdout = "b: 16\n" },
        .{ .app = "test/fx/comptime_demand_pack_direct.roc", .no_cache = false, .stdout = "c: 6\n" },
        .{ .app = "test/fx/comptime_demand_pack_via_fn.roc", .no_cache = false, .stdout = "b: 16\n" },
        .{ .app = "test/fx/comptime_demand_pack_via_fn.roc", .no_cache = true, .stdout = "b: 16\n" },
        .{ .app = "test/fx/comptime_demand_pack_none.roc", .no_cache = false, .stdout = "a: 42\n" },
    };
    for (steps) |step| {
        const run = try buildAndRunComptimeDemandPackApp(allocator, tmp_path, step.app, step.no_cache, &cache_env);
        defer run.deinit(allocator);
        try testing.expectEqualStrings(step.stdout, run.stdout);
        try testing.expect(run.base);
    }
}
