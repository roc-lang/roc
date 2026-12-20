//! Fuzzing for Roc type checking with generated well-typed source.
//!
//! The first input byte selects the specialization strategy checking runs
//! compile-time evaluation under, as `roc check --specialize` does
//! (`CompileConfig.checkStrategyFromByte`); the rest generates the source.
//!
//! To build just the repro executable:
//!   zig build build-repro-typecheck
//!
//! To run one input:
//!   ./zig-out/bin/repro-typecheck --verbose <seed_file>
//!
//! To run with AFL++:
//!   zig build -Dfuzz
//!   mkdir -p /tmp/roc-typecheck-corpus
//!   printf '\0' > /tmp/roc-typecheck-corpus/seed
//!   ./zig-out/AFLplusplus/bin/afl-fuzz -i /tmp/roc-typecheck-corpus -o /tmp/roc-typecheck-out zig-out/bin/fuzz-typecheck

const std = @import("std");
const build_options = @import("build_options");
const CompileConfig = @import("CompileConfig.zig");
const FuzzHarness = @import("FuzzHarness.zig");
const FuzzReader = @import("FuzzReader.zig");
const TypedCodeGenerator = @import("TypedCodeGenerator.zig");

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

    var generator = TypedCodeGenerator.init(gpa, &reader);
    defer generator.deinit();
    generator.setAllowEffectfulExpects(true);
    generator.generateModules() catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during typecheck fuzz source generation"),
    };

    var generated_files_buf: [TypedCodeGenerator.max_modules]FuzzHarness.GeneratedFile = undefined;
    for (0..generator.moduleCount()) |index| {
        generated_files_buf[index] = .{ .name = generator.moduleFileName(index), .source = generator.moduleOutput(index) };
    }
    const generated_files = generated_files_buf[0..generator.moduleCount()];
    if (debug) {
        std.debug.print("Input length: {d}, bytes consumed: {d}\n", .{ input.len, reader.position });
        FuzzHarness.printGeneratedFiles(generated_files);
    }

    const fuzz_io = std.Io.Threaded.global_single_threaded.io();
    const tmp_root = "/tmp/roc-fuzz-typecheck";
    const abs_paths = FuzzHarness.writeGeneratedFiles(gpa, fuzz_io, tmp_root, generated_files) catch @panic("failed to write generated typecheck fuzz source");
    defer FuzzHarness.cleanGeneratedDirs(fuzz_io, tmp_root);
    defer FuzzHarness.freeGeneratedPaths(gpa, abs_paths);

    const cwd = std.Io.Dir.cwd().realPathFileAlloc(fuzz_io, ".", gpa) catch @panic("failed to resolve cwd");
    defer gpa.free(cwd);

    var build_env = CompileConfig.initBuildEnv(gpa, fuzz_io, cwd, strategy) catch @panic("OOM during BuildEnv init");
    defer build_env.deinit();

    FuzzHarness.isolatePackages(&build_env, tmp_root);
    build_env.setPostCheckPublicationMode(.none);

    build_env.build(abs_paths[generator.mainModule()]) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during generated source typecheck"),
        else => {},
    };

    FuzzHarness.assertNoBlockingReports(&build_env, debug, generated_files, "generated typecheck fuzz source produced blocking report") catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM while draining typecheck fuzz reports"),
    };
}
