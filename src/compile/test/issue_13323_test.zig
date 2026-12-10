//! repro for https://github.com/roc-lang/roc/issues/13323
//!
//! A function that builds a list of many interpolated strings must not reach
//! LLVM as one basic block whose length grows with the list. LLVM's
//! SelectionDAG list schedulers are superlinear in block size, so such a
//! block costs minutes of `roc build --opt=speed` time.
const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const harness = @import("lower_to_lir_harness.zig");

const small_list = 200;
const large_list = 800;

/// The longest run of instructions in one basic block of the printed module.
/// Static allocas are skipped: they only reserve frame space and emit no code.
fn longestBlock(ir: []const u8) usize {
    var longest: usize = 0;
    var current: usize = 0;
    var in_function = false;
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        if (std.mem.startsWith(u8, line, "define ")) {
            in_function = true;
            current = 0;
            continue;
        }
        if (!in_function or line.len == 0) continue;
        if (line[0] != ' ' and line[0] != '\t') {
            longest = @max(longest, current);
            current = 0;
            if (line[0] == '}') in_function = false;
            continue;
        }
        if (std.mem.find(u8, line, " = alloca ") == null) current += 1;
    }
    return longest;
}

var measured_block: usize = 0;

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
    codegen.printEntrypointModule("issue_13323", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
    measured_block = longestBlock(ir.written());
}

/// The issue's program: `greet` builds a list of `elements` interpolated
/// strings and joins them.
fn longestBlockAt(elements: usize) (std.Io.Writer.Error || harness.LowerToLirHarnessError)!usize {
    var app: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer app.deinit();
    try app.writer.writeAll("greet : Str -> Str\ngreet = |name| {\n    parts = [\n");
    for (0..elements) |i| try app.writer.print("        \"line {d} for ${{name}} and some literal text\",\n", .{i});
    try app.writer.writeAll(
        \\    ]
        \\    Str.join_with(parts, "\n")
        \\}
        \\
        \\main! = |args| {
        \\    echo!("${Str.inspect(greet(List.len(args).to_str()).count_utf8_bytes())}\n")
        \\    Ok({})
        \\}
    );
    try harness.runLoweredInspection(app.written(), .{ .inline_mode = .wrappers }, measure);
    return measured_block;
}

test "issue 13323: quadrupling interpolated list elements at most doubles the longest basic block" {
    const at_small = try longestBlockAt(small_list);
    const at_large = try longestBlockAt(large_list);

    try std.testing.expect(at_small > 0);
    // Past a few thousand instructions a longer block only costs LLVM's
    // schedulers more time, so the longest block stays bounded as the list
    // grows rather than growing with it.
    if (at_large > 2 * at_small) {
        std.debug.print("longest block: {d} instructions at {d} elements, {d} at {d}\n", .{
            at_small,
            small_list,
            at_large,
            large_list,
        });
        return error.TestUnexpectedResult;
    }
}
