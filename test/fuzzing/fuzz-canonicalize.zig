//! Fuzzing for the Roc canonicalization phase
//!
//! This fuzzer tests the canonicalization phase of the Roc compiler, which transforms
//! the parsed AST into a canonical intermediate representation (CIR). The fuzzer is
//! designed to bias toward inputs that successfully parse and pass through canonicalization
//! without errors, as these provide better code coverage for finding edge cases.
//!
//! The input's last byte selects the specialization strategy checking runs
//! compile-time evaluation under, as `roc check --specialize` does
//! (`CompileConfig.checkStrategyFromByte`), and is not part of the source. A
//! file ending in a newline selects `.boxy`, the `roc check` default, so a
//! corpus of Roc files loses only its final newline.
//!
//! ## Building
//!
//! Note: Compiling the fuzz tests requires llvm and does not currently work in our nix shell on all systems.
//!
//! To build with fuzzing support:
//!   zig build -Dfuzz
//!
//! To build just the repro executable (no AFL++ required):
//!   zig build build-repro-canonicalize
//!
//! ## Running
//!
//! To run the fuzzer:
//!  1. zig build -Dfuzz
//!  2. zig build run-snapshot-tool -- --fuzz-corpus /tmp/corpus  # Optional: generate corpus from snapshots
//!  3. ./zig-out/AFLplusplus/bin/afl-fuzz -i test/fuzzing/corpus/canonicalize -x src/parse/roc.dict -o /tmp/canonicalize-out/ zig-out/bin/fuzz-canonicalize
//!
//! To reproduce a crash:
//!   ./zig-out/bin/repro-canonicalize /tmp/canonicalize-out/default/crashes/id:000000...
//!   # Or with verbose output:
//!   ./zig-out/bin/repro-canonicalize --verbose /tmp/canonicalize-out/default/crashes/id:000000...
//!
//! ## Corpus
//!
//! test/fuzzing/corpus/canonicalize/ holds small Roc programs and past crash reproducers.
//! `zig build run-test-fuzz-corpus` replays it, and it is a good starting corpus: the
//! programs explore more of the canonicalization code paths than inputs that stop at
//! parse errors.
//!
//! Other afl commands also available in `./zig-out/AFLplusplus/bin`

const std = @import("std");
const build_options = @import("build_options");
const CompileConfig = @import("CompileConfig.zig");
const FuzzHarness = @import("FuzzHarness.zig");

/// The source and strategy an input selects: its last byte is the
/// strategy's, and everything before it is the source.
const Split = struct {
    source: []const u8,
    strategy: CompileConfig.SpecializationStrategy,

    fn of(input: []const u8) Split {
        if (input.len == 0) return .{ .source = input, .strategy = CompileConfig.checkStrategyFromByte(0) };
        return .{ .source = input[0 .. input.len - 1], .strategy = CompileConfig.checkStrategyFromByte(input[input.len - 1]) };
    }
};

/// Print the compiler configuration `input` selects (read by the repro
/// executable).
pub fn describeInput(input: []const u8) void {
    CompileConfig.printCheck(Split.of(input).strategy);
}

/// Hook for AFL++ to initialize the fuzz test environment.
pub export fn zig_fuzz_init() void {
    FuzzHarness.installCrashHandling();
}

/// Hook for AFL++ to run the fuzz test.
pub export fn zig_fuzz_test(buf: [*]u8, len: isize) void {
    zig_fuzz_test_inner(buf, len, false);
}

/// Inner implementation that can be called with debug flag for repro executable
pub fn zig_fuzz_test_inner(buf: [*]u8, len: isize, debug: bool) void {
    // We reinitialize the gpa on every loop of the fuzzer.
    // This enables the gpa to do leak checking on each iteration.
    var gpa_impl = std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer {
        _ = build_options.debugGpaOk(gpa_impl.deinit());
    }
    const gpa = gpa_impl.allocator();

    const split = Split.of(buf[0..@intCast(len)]);
    const input = split.source;

    if (debug) {
        std.debug.print("Input:\n==========\n{s}\n==========\n\n", .{input});
    }

    const fuzz_io = std.Io.Threaded.global_single_threaded.io();
    const tmp_root = "/tmp/roc-fuzz-canonicalize";
    const generated_files = [_]FuzzHarness.GeneratedFile{
        .{ .name = "fuzz_input.roc", .source = input },
    };
    const abs_paths = FuzzHarness.writeGeneratedFiles(gpa, fuzz_io, tmp_root, &generated_files) catch return;
    defer FuzzHarness.cleanGeneratedDirs(fuzz_io, tmp_root);
    defer FuzzHarness.freeGeneratedPaths(gpa, abs_paths);

    // Process the input through BuildEnv
    // Panic on OOM so AFL++ knows it's a resource issue, not a bug in the fuzzed code
    const cwd = std.Io.Dir.cwd().realPathFileAlloc(fuzz_io, ".", gpa) catch @panic("Failed to get cwd");
    defer gpa.free(cwd);
    var build_env = CompileConfig.initBuildEnv(gpa, fuzz_io, cwd, split.strategy) catch @panic("OOM during BuildEnv init");
    defer build_env.deinit();
    FuzzHarness.isolatePackages(&build_env, tmp_root);

    build_env.build(abs_paths[0]) catch |err| {
        switch (err) {
            error.OutOfMemory => @panic("OOM"),
            else => {},
        }
    };

    // Drain reports
    const drained = build_env.drainReports() catch return;
    defer {
        for (drained) |mod| {
            gpa.free(mod.abs_path);
            for (mod.reports) |*report| {
                var mut_report = report;
                mut_report.deinit();
            }
            gpa.free(mod.reports);
        }
        gpa.free(drained);
    }

    if (debug) {
        var total_reports: usize = 0;
        for (drained) |mod| {
            total_reports += mod.reports.len;
        }
        std.debug.print("Processing completed with {} reports\n", .{total_reports});
        if (total_reports > 0) {
            std.debug.print("Reports:\n", .{});
            for (drained) |mod| {
                for (mod.reports) |report| {
                    std.debug.print("  - {s}\n", .{report.title});
                }
            }
        }
    }

    // Success! The input passed through the full compiler pipeline
    // The fuzzer will be biased toward inputs that reach this point
    // since they provide more code coverage
}
