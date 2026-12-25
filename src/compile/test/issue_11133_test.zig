//! An optimized build hands LLVM functions whose size does not depend on how
//! many procedures the program has. Several LLVM passes scan a whole function
//! or block for each instruction in it, so their cost grows with the square of
//! a function's size: inlining a program's calls into ever larger functions
//! makes LLVM's time quadratic in the program, while adding more functions of
//! bounded size keeps it proportional.
const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const harness = @import("lower_to_lir_harness.zig");

/// Procedure counts, each twice the one before.
const proc_counts = [_]usize{ 64, 128, 256 };

/// The sum over the printed module's functions of the square of each one's
/// instruction count: the work of a pass quadratic in function size. Static
/// allocas are skipped: they only reserve frame space and emit no code.
fn quadraticPassWork(ir: []const u8) usize {
    var work: usize = 0;
    var instructions: usize = 0;
    var in_function = false;
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        if (std.mem.startsWith(u8, line, "define ")) {
            in_function = true;
            instructions = 0;
        } else if (in_function and std.mem.startsWith(u8, line, "}")) {
            work += instructions * instructions;
            in_function = false;
        } else if (in_function and std.mem.startsWith(u8, line, " ") and std.mem.find(u8, line, " = alloca ") == null) {
            instructions += 1;
        }
    }
    return work;
}

var measured_work: usize = 0;

fn measure(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(
        std.testing.allocator,
        &lowered.lir_result.store,
        builtin.target,
    );
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;

    var ir: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer ir.deinit();
    codegen.printEntrypointModule("issue_11133", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
    measured_work = quadraticPassWork(ir.written());
}

/// Lower, as `--opt=speed` does, a binary call tree of `procs` procedures.
/// Each has exactly one call site, so nothing but the inliner's size bound
/// keeps the tree from collapsing into one function.
fn workAt(procs: usize) (std.Io.Writer.Error || harness.LowerToLirHarnessError)!usize {
    var app: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer app.deinit();
    for (0..procs) |i| {
        const left = 2 * i + 1;
        const right = 2 * i + 2;
        try app.writer.print("f{d} : Str -> Str\nf{d} = |s| {{\n    a = Str.concat(s, \"1\")\n", .{ i, i });
        if (right < procs) {
            try app.writer.print("    Str.concat(f{d}(a), f{d}(a))\n", .{ left, right });
        } else if (left < procs) {
            try app.writer.print("    f{d}(a)\n", .{left});
        } else {
            try app.writer.writeAll("    a\n");
        }
        try app.writer.writeAll("}\n\n");
    }
    try app.writer.writeAll(
        \\main! = |args| {
        \\    echo!(f0(args.len().to_str()))
        \\    Ok({})
        \\}
    );
    try harness.runLoweredInspection(app.written(), .{
        .inline_mode = .wrappers,
        .optimized_lir = true,
        .include_internal_static_data = true,
    }, measure);
    return measured_work;
}

test "issue 11133: the code an optimized build hands LLVM stays proportional to procedure count" {
    var work: [proc_counts.len]usize = undefined;
    for (proc_counts, &work) |procs, *out| out.* = try workAt(procs);

    // The second step adds twice the procedures the first does, so it adds
    // twice the work when function sizes are bounded and four times when the
    // program collapses into one function.
    const first_step = work[1] - work[0];
    const second_step = work[2] - work[1];
    try std.testing.expect(first_step > 0);
    if (second_step > 3 * first_step) {
        std.debug.print("quadratic-pass work at {any} procedures: {any}\n", .{ proc_counts, work });
        return error.TestUnexpectedResult;
    }
}
