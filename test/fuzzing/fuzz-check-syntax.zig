//! Fuzzing for `roc check` on generated modules that use nearly all of Roc's
//! syntax.
//!
//! Each input generates a module with `SyntaxGenerator`, the generator behind
//! `fuzz-format`, and checks it as `roc check --no-cache` does: parse,
//! canonicalize, type check and evaluate compile-time constants. The
//! generated modules parse, but are mostly ill-typed and often refer to names
//! they never declare, so the checker sees structured erroneous programs that
//! use headers, type declarations with `where` clauses, `var`, `for`,
//! `while`, `return`, `?`, lambdas, guards, and open records and unions.
//! The generator reuses the names a module declares, so many references
//! resolve and checking runs past name resolution.
//!
//! The oracle is crash-only: reports about the program are expected, and only
//! a panic, failed assertion, fault or hang is a finding.
//!
//! The first input byte selects the specialization strategy checking runs
//! compile-time evaluation under, as `roc check --specialize` does
//! (`CompileConfig.checkStrategyFromByte`); the rest generates the module.
//!
//! To build just the repro executable:
//!   zig build build-repro-check-syntax
//!
//! To run one input, printing the generated module and its reports:
//!   ./zig-out/bin/repro-check-syntax --verbose <seed_file>
//!
//! To run with AFL++:
//!   zig build -Dfuzz -Dtarget=native-native-gnu build-fuzz-check-syntax
//!   afl-fuzz -i test/fuzzing/corpus/check-syntax -o /tmp/roc-check-syntax-out zig-out/bin/fuzz-check-syntax

const std = @import("std");
const build_options = @import("build_options");
const CompileConfig = @import("CompileConfig.zig");
const FuzzHarness = @import("FuzzHarness.zig");
const FuzzReader = @import("FuzzReader.zig");
const SyntaxGenerator = @import("SyntaxGenerator.zig");

pub export fn zig_fuzz_init() void {
    FuzzHarness.installCrashHandling();
}

pub export fn zig_fuzz_test(buf: [*]u8, len: isize) void {
    zig_fuzz_test_inner(buf, len, false);
}

/// Print the compiler configuration `input` selects (read by the repro
/// executable).
pub fn describeInput(input: []const u8) void {
    var reader = FuzzReader.init(input);
    CompileConfig.printCheck(CompileConfig.checkStrategyFromByte(reader.readByte()));
}

pub fn zig_fuzz_test_inner(buf: [*]u8, len: isize, debug: bool) void {
    var gpa_impl = std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer {
        _ = build_options.debugGpaOk(gpa_impl.deinit());
    }
    const gpa = gpa_impl.allocator();

    const input = buf[0..@intCast(len)];
    var reader = FuzzReader.init(input);
    const strategy = CompileConfig.checkStrategyFromByte(reader.readByte());

    var generator = SyntaxGenerator.init(gpa, &reader);
    defer generator.deinit();
    generator.generateModule() catch @panic("OOM during check-syntax fuzz source generation");

    const generated_files = [_]FuzzHarness.GeneratedFile{
        .{ .name = "fuzz_input.roc", .source = generator.getOutput() },
    };
    if (debug) {
        std.debug.print("Input length: {d}, bytes consumed: {d}\n", .{ input.len, reader.position });
        FuzzHarness.printGeneratedFiles(&generated_files);
    }

    const fuzz_io = std.Io.Threaded.global_single_threaded.io();
    const tmp_root = "/tmp/roc-fuzz-check-syntax";
    const abs_paths = FuzzHarness.writeGeneratedFiles(gpa, fuzz_io, tmp_root, &generated_files) catch @panic("failed to write generated check-syntax fuzz source");
    defer FuzzHarness.cleanGeneratedDirs(fuzz_io, tmp_root);
    defer FuzzHarness.freeGeneratedPaths(gpa, abs_paths);

    const cwd = std.Io.Dir.cwd().realPathFileAlloc(fuzz_io, ".", gpa) catch @panic("failed to resolve cwd");
    defer gpa.free(cwd);

    var build_env = CompileConfig.initBuildEnv(gpa, fuzz_io, cwd, strategy) catch @panic("OOM during BuildEnv init");
    defer build_env.deinit();
    FuzzHarness.isolatePackages(&build_env, tmp_root);

    build_env.build(abs_paths[0]) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during check-syntax fuzz build"),
        // Any other error is a report about the program.
        else => {},
    };

    const drained = build_env.drainReports() catch @panic("OOM while draining check-syntax fuzz reports");
    defer build_env.freeDrainedReports(drained);
    if (debug) {
        var total: usize = 0;
        for (drained) |mod| total += mod.reports.len;
        std.debug.print("Checking completed with {d} reports\n", .{total});
        for (drained) |mod| {
            for (mod.reports) |report| {
                std.debug.print("Report: {s} ({s})\n", .{ report.title, @tagName(report.severity) });
            }
        }
    }
}
