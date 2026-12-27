//! Differential execution fuzzer for Roc lowering strategies, optimizer
//! passes, and runtime backends (interpreter, native dev backend, and wasm).
//!
//! To build just the repro executable:
//!   zig build build-repro-eval
//!   zig build build-repro-eval-debug
//!
//! To run one input:
//!   ./zig-out/bin/repro-eval-debug --verbose <seed_file>

const EvalFuzzShared = @import("EvalFuzzShared.zig");
const FuzzHarness = @import("FuzzHarness.zig");

const target_backends = [_]EvalFuzzShared.Backend{ .interpreter, .dev, .wasm };

/// Initialize fault handling for the fuzzing thread.
pub export fn zig_fuzz_init() void {
    FuzzHarness.installCrashHandling();
}

/// AFL++ fuzzing entry point.
pub export fn zig_fuzz_test(buf: [*]u8, len: isize) void {
    zig_fuzz_test_inner(buf, len, false);
}

/// Print the differential execution matrix and runtime seed selected by `input`
/// (read by `repro-eval`).
pub fn describeInput(input: []const u8) void {
    EvalFuzzShared.describeInput(&target_backends, input);
}

/// Execute one differential fuzzing iteration across `[.interpreter, .dev, .wasm]`.
pub fn zig_fuzz_test_inner(buf: [*]u8, len: isize, debug: bool) void {
    EvalFuzzShared.runDifferentialFuzz(&target_backends, buf, len, debug);
}
