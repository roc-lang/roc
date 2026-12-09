//! A checked `I128` multiply performs the product inline in the emitted LLVM
//! IR, so operands that fit in 64 bits (the common case) are multiplied
//! without a call into `roc_builtins_num_mul_with_overflow_i128`.
const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const harness = @import("lower_to_lir_harness.zig");

const mul_builtin = "@roc_builtins_num_mul_with_overflow_i128(";

/// Whether `line` multiplies 128-bit integers inline: an LLVM `mul` on `i128`
/// or a call to `llvm.smul.with.overflow.i128`.
fn isInlineI128Multiply(line: []const u8) bool {
    if (std.mem.find(u8, line, "@llvm.smul.with.overflow.i128(") != null) return true;
    const trimmed = std.mem.trimStart(u8, line, " \t");
    const eq = std.mem.find(u8, trimmed, " = ") orelse return false;
    const rhs = trimmed[eq + 3 ..];
    return std.mem.startsWith(u8, rhs, "mul i128 ") or
        std.mem.startsWith(u8, rhs, "mul nsw i128 ") or
        std.mem.startsWith(u8, rhs, "mul nuw i128 ") or
        std.mem.startsWith(u8, rhs, "mul nuw nsw i128 ");
}

const Counts = struct {
    /// Functions that call the checked 128-bit multiply builtin.
    calling_builtin: usize = 0,
    /// Of those, functions with no inline 128-bit multiply next to the call.
    /// Cold-path shims are not counted.
    calling_builtin_without_inline_multiply: usize = 0,
    /// Functions with an inline 128-bit multiply.
    with_inline_multiply: usize = 0,
};

fn countFunctions(ir: []const u8) Counts {
    var counts: Counts = .{};
    var in_function = false;
    var calls_builtin = false;
    var multiplies_inline = false;
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        if (std.mem.startsWith(u8, line, "define ")) {
            // A cold-path shim exists only to forward to the builtin.
            in_function = std.mem.find(u8, line, "@roc_cold_shim.") == null;
            calls_builtin = false;
            multiplies_inline = false;
            continue;
        }
        if (!in_function) continue;
        if (std.mem.startsWith(u8, line, "}")) {
            in_function = false;
            if (calls_builtin) {
                counts.calling_builtin += 1;
                if (!multiplies_inline) counts.calling_builtin_without_inline_multiply += 1;
            }
            if (multiplies_inline) counts.with_inline_multiply += 1;
            continue;
        }
        if (std.mem.find(u8, line, mul_builtin) != null) calls_builtin = true;
        if (isInlineI128Multiply(line)) multiplies_inline = true;
    }
    return counts;
}

fn expectInlineCheckedI128Multiply(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(
        std.testing.allocator,
        &lowered.lir_result.store,
        builtin.target,
    );
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;

    var ir: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer ir.deinit();
    codegen.printEntrypointModule("issue_13233", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };

    const counts = countFunctions(ir.written());
    if (counts.with_inline_multiply == 0 or counts.calling_builtin_without_inline_multiply != 0) {
        std.debug.print(
            "checked I128 multiply: {d} functions multiply i128 inline; {d} call the builtin, {d} of them with no inline multiply\n",
            .{ counts.with_inline_multiply, counts.calling_builtin, counts.calling_builtin_without_inline_multiply },
        );
        return error.TestUnexpectedResult;
    }
}

test "issue 13233: a checked I128 multiply emits an inline multiply, not only a builtin call" {
    // Expected: the function computing `a * b` on `I128` multiplies inline
    // (a 64-bit fast path with the builtin as a cold fallback, or LLVM's
    // `smul.with.overflow.i128`). Actual: it always calls
    // `roc_builtins_num_mul_with_overflow_i128`, which costs about six times
    // `times_wrap` per multiply.
    try harness.runLoweredInspection(
        \\main! = |args| {
        \\    a = args.len().to_i64_wrap().to_i128() - 500_000
        \\    b = args.len().to_i64_wrap().to_i128() + 3
        \\    echo!((a * b).to_str())
        \\    Ok({})
        \\}
    , .{}, expectInlineCheckedI128Multiply);
}
