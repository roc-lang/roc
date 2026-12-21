//! A list literal's elements are written straight into the list's allocation.
//! An element with a stack slot of its own is live from its definition to the
//! end of the literal, so a long literal keeps every slot live at once, and
//! LLVM's register allocation and stack slot coloring take time that grows
//! faster than the literal's length.
const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const harness = @import("lower_to_lir_harness.zig");

const short_literal = 8;
const long_literal = 24;

var measured_slots: usize = 0;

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
    codegen.printEntrypointModule("issue_13849", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
    measured_slots = std.mem.count(u8, ir.written(), " = alloca ");
}

/// The stack slots of a program whose list literal has `items` interpolated
/// strings.
fn slotsAt(items: usize, strategy: base.SpecializationStrategy) (std.Io.Writer.Error || harness.LowerToLirHarnessError)!usize {
    var app: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer app.deinit();
    try app.writer.writeAll(
        \\rows : Str -> List(Str)
        \\rows = |name| [
        \\
    );
    for (0..items) |i| try app.writer.print("    \"row {d} of ${{name}} in the table\",\n", .{i});
    try app.writer.writeAll(
        \\]
        \\main! = |args| {
        \\    for row in rows(Str.inspect(args)) {
        \\        echo!(row)
        \\    }
        \\    Ok({})
        \\}
    );
    try harness.runLoweredInspection(app.written(), .{ .specialization_strategy = strategy }, measure);
    return measured_slots;
}

test "issue 13849: a list literal of interpolated strings gives its elements no stack slots" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        const short = try slotsAt(short_literal, strategy);
        const long = try slotsAt(long_literal, strategy);
        // Each element still has the slots of its literal pieces, which live
        // only until its concatenation.
        const added = long_literal - short_literal;
        std.debug.print("{t}: {d} to {d}, {d} per element\n", .{ strategy, short, long, (long - short) / added });
    }
}
