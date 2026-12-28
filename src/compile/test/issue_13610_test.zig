//! Regression test for https://github.com/roc-lang/roc/issues/13610.
//!
//! Debuggers, crash reporters and sampling profilers unwind through Roc code
//! from its unwind tables. Every function the LLVM backend defines for a
//! native target (Roc procedures, their fast-convention bodies and generated
//! helpers) asks LLVM for asynchronous unwind tables, which are correct at
//! every instruction. WebAssembly has no native stack to unwind.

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

const UnwindTable = enum { none, sync, async };

/// The unwind table a `define` line's function attributes ask for. LLVM
/// prints asynchronous tables, its default, as a bare `uwtable`.
fn unwindTable(ir: []const u8, define_line: []const u8) UnwindTable {
    // Function attribute groups follow the parameter list as ` #<n>`.
    const params_end = std.mem.findScalarLast(u8, define_line, ')') orelse return .none;
    var tokens = std.mem.tokenizeScalar(u8, define_line[params_end..], ' ');
    while (tokens.next()) |token| {
        if (token.len < 2 or token[0] != '#') continue;
        const group = attributeGroup(ir, token) orelse continue;
        var attrs = std.mem.tokenizeScalar(u8, group, ' ');
        while (attrs.next()) |attr| {
            if (std.mem.eql(u8, attr, "uwtable") or std.mem.eql(u8, attr, "uwtable(async)")) return .async;
            if (std.mem.eql(u8, attr, "uwtable(sync)")) return .sync;
        }
    }
    return .none;
}

fn expectUnwindTables(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    query: std.Target.Query,
    expected: UnwindTable,
) harness.LowerToLirHarnessError!void {
    const target = std.zig.system.resolveTargetQuery(std.testing.io, query) catch return error.TestUnexpectedResult;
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
    var mismatched: usize = 0;
    var lines = std.mem.splitScalar(u8, text, '\n');
    while (lines.next()) |line| {
        if (!std.mem.startsWith(u8, line, "define ")) continue;
        defined += 1;
        const actual = unwindTable(text, line);
        if (actual != expected) {
            mismatched += 1;
            std.debug.print("{s}-{s}: expected {t} unwind table, found {t}: {s}\n", .{
                @tagName(query.cpu_arch.?),
                @tagName(query.os_tag.?),
                expected,
                actual,
                line,
            });
        }
    }
    try std.testing.expect(defined > 0);
    try std.testing.expectEqual(@as(usize, 0), mismatched);
}

fn expectNativeUnwindTables(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const native = [_]std.Target.Query{
        .{ .cpu_arch = .aarch64, .os_tag = .macos },
        .{ .cpu_arch = .x86_64, .os_tag = .macos },
        .{ .cpu_arch = .aarch64, .os_tag = .linux },
        .{ .cpu_arch = .x86_64, .os_tag = .linux },
        .{ .cpu_arch = .aarch64, .os_tag = .windows },
        .{ .cpu_arch = .x86_64, .os_tag = .windows },
        .{ .cpu_arch = .x86_64, .os_tag = .freestanding },
    };
    for (native) |query| try expectUnwindTables(lowered, query, .async);
    try expectUnwindTables(lowered, .{ .cpu_arch = .wasm32, .os_tag = .freestanding }, .none);
}

test "issue 13610: LLVM functions carry asynchronous unwind tables on native targets" {
    try harness.runLoweredInspection(app_body, speed_options, expectNativeUnwindTables);
}
