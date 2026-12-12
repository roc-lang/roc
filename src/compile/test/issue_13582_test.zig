//! `I16x8.dot_pairs` lowers to NEON's widening multiplies and pairwise add
//! on aarch64 (`smull`, `smull2`, `addp`), not to a multiply on operands
//! widened to `<8 x i32>`.

const std = @import("std");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");

const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\main! = |args| {
    \\    count = args.len().to_u8_wrap()
    \\    dot = I16x8.splat(count.to_i16()).dot_pairs(I16x8.splat(3))
    \\    echo!(dot.get_lane(0).to_str())
    \\    Ok({})
    \\}
;

/// The post-check settings `roc build` uses at `--opt=speed`.
const speed_options: harness.LirLoweringOptions = .{
    .inline_mode = .wrappers,
    .spec_constr_clone_inlining = .all_calls,
    .consume_dead_boxes = true,
    .list_in_place_map = true,
    .prove_ranges = true,
};

fn printIr(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    target: std.Target,
    ir: *std.Io.Writer.Allocating,
) harness.LowerToLirHarnessError!void {
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(
        std.testing.allocator,
        &lowered.lir_result.store,
        target,
    );
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;
    codegen.printEntrypointModule("issue_13582", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
}

fn expectDotPairsStaysInFourLanes(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) harness.LowerToLirHarnessError!void {
    // On x86, `dot_pairs` is a PMADDWD intrinsic call.
    const x86 = std.zig.system.resolveTargetQuery(std.testing.io, .{ .cpu_arch = .x86_64, .os_tag = .linux }) catch return error.TestUnexpectedResult;
    var x86_ir: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer x86_ir.deinit();
    try printIr(lowered, x86, &x86_ir);
    try std.testing.expect(std.mem.find(u8, x86_ir.written(), "@llvm.x86.sse2.pmadd.wd(") != null);

    // On aarch64, `dot_pairs` is two four-lane widening multiplies and a
    // pairwise add, never a multiply on `<8 x i32>` operands.
    const aarch64 = std.zig.system.resolveTargetQuery(std.testing.io, .{ .cpu_arch = .aarch64, .os_tag = .macos }) catch return error.TestUnexpectedResult;
    var arm_ir: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer arm_ir.deinit();
    try printIr(lowered, aarch64, &arm_ir);
    const arm = arm_ir.written();
    const widened_muls = std.mem.count(u8, arm, "mul <8 x i32>");
    const smulls = std.mem.count(u8, arm, "@llvm.aarch64.neon.smull.v4i32(");
    const addps = std.mem.count(u8, arm, "@llvm.aarch64.neon.addp.v4i32(");
    if (widened_muls != 0 or smulls == 0 or addps == 0) {
        std.debug.print("aarch64 IR: {d} `mul <8 x i32>`, {d} smull calls, {d} addp calls\n", .{ widened_muls, smulls, addps });
        return error.TestUnexpectedResult;
    }
}

test "issue 13582: I16x8.dot_pairs on aarch64 does not widen to <8 x i32>" {
    try harness.runLoweredInspection(app_body, speed_options, expectDotPairsStaysInFourLanes);
}
