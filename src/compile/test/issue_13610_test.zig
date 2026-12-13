//! Regression test for https://github.com/roc-lang/roc/issues/13610.
//!
//! Apple's arm64 ABI requires x29 to always address a valid frame record, and
//! clang on Apple targets keeps frame pointers by default. Every function the
//! LLVM backend defines for an aarch64 macOS target (Roc procedures, their
//! fast-convention bodies, and generated helpers) carries a `frame-pointer`
//! attribute of `non-leaf` or `all`, so a profiler can walk the frame-pointer
//! chain through Roc code.

const std = @import("std");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");

const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\fib : U64 -> U64
    \\fib = |n| if n < 2 n else fib(n - 1) + fib(n - 2)
    \\
    \\main! = |args| {
    \\    words = List.repeat("x", args.len() + 3)
    \\    echo!("${fib(args.len() + 20).to_str()} ${Str.join_with(words, ",")}")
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

/// The text inside `attributes #<group> = { ... }`, if the module declares it.
fn attributeGroup(ir: []const u8, group: []const u8) ?[]const u8 {
    var buf: [64]u8 = undefined;
    const header = std.fmt.bufPrint(&buf, "\nattributes {s} = {{", .{group}) catch return null;
    const start = (std.mem.find(u8, ir, header) orelse return null) + header.len;
    const end = start + (std.mem.findScalar(u8, ir[start..], '}') orelse return null);
    return ir[start..end];
}

/// Whether the `define` line's function attributes keep a frame pointer.
fn keepsFramePointer(ir: []const u8, define_line: []const u8) bool {
    const keep = [_][]const u8{ "\"frame-pointer\"=\"non-leaf\"", "\"frame-pointer\"=\"all\"" };
    for (keep) |attr| if (std.mem.find(u8, define_line, attr) != null) return true;
    // Function attribute groups follow the parameter list as ` #<n>`.
    const params_end = std.mem.findScalarLast(u8, define_line, ')') orelse return false;
    var tokens = std.mem.tokenizeScalar(u8, define_line[params_end..], ' ');
    while (tokens.next()) |token| {
        if (token.len < 2 or token[0] != '#') continue;
        const group = attributeGroup(ir, token) orelse continue;
        for (keep) |attr| if (std.mem.find(u8, group, attr) != null) return true;
    }
    return false;
}

fn expectFramePointers(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const target = std.zig.system.resolveTargetQuery(std.testing.io, .{ .cpu_arch = .aarch64, .os_tag = .macos }) catch return error.TestUnexpectedResult;
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(
        std.testing.allocator,
        &lowered.lir_result.store,
        target,
    );
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;

    var ir: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer ir.deinit();
    codegen.printEntrypointModule("issue_13610", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
    const text = ir.written();

    var defined: usize = 0;
    var missing: usize = 0;
    var lines = std.mem.splitScalar(u8, text, '\n');
    while (lines.next()) |line| {
        if (!std.mem.startsWith(u8, line, "define ")) continue;
        defined += 1;
        if (!keepsFramePointer(text, line)) {
            missing += 1;
            std.debug.print("no frame-pointer chain: {s}\n", .{line});
        }
    }
    try std.testing.expect(defined > 0);
    try std.testing.expectEqual(@as(usize, 0), missing);
}

test "issue 13610: LLVM functions for aarch64 macOS keep a frame-pointer chain" {
    try harness.runLoweredInspection(app_body, speed_options, expectFramePointers);
}
