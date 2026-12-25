//! Regression test for https://github.com/roc-lang/roc/issues/14858.
//!
//! A speed build expands a small loop-free helper into every call site in a
//! tight loop when the only calls the helper makes are cheap inlinable
//! builtins such as `List.set`.
const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const harness = @import("lower_to_lir_harness.zig");

/// `main!` holds the program's only loop, so every procedure it calls is a
/// loop-free helper: `qr`, and `rotl32` if it is still a call.
const app =
    \\rotl32 : U32, U8 -> U32
    \\rotl32 = |v, r|
    \\    (v.shl_wrap(r)).bitwise_or(v.shr_zf_wrap(32.U8 - r))
    \\
    \\main! = |args| {
    \\    var $s = List.repeat(1.U32, 16)
    \\    var $r = 0
    \\    while $r < args.len() {
    \\        qr = |st, a, b, c, d| {
    \\            var $st = st
    \\            var $va = $st.get(a) ?? 0.U32
    \\            var $vb = $st.get(b) ?? 0.U32
    \\            var $vc = $st.get(c) ?? 0.U32
    \\            var $vd = $st.get(d) ?? 0.U32
    \\
    \\            $va = $va.plus_wrap($vb)
    \\            $vd = rotl32($vd.bitwise_xor($va), 16.U8)
    \\            $vc = $vc.plus_wrap($vd)
    \\            $vb = rotl32($vb.bitwise_xor($vc), 12.U8)
    \\            $va = $va.plus_wrap($vb)
    \\            $vd = rotl32($vd.bitwise_xor($va), 8.U8)
    \\            $vc = $vc.plus_wrap($vd)
    \\            $vb = rotl32($vb.bitwise_xor($vc), 7.U8)
    \\
    \\            $st = $st.set(a, $va) ?? $st
    \\            $st = $st.set(b, $vb) ?? $st
    \\            $st = $st.set(c, $vc) ?? $st
    \\            $st = $st.set(d, $vd) ?? $st
    \\            $st
    \\        }
    \\        $s = qr($s, 0, 4, 8, 12)
    \\        $s = qr($s, 1, 5, 9, 13)
    \\        $s = qr($s, 2, 6, 10, 14)
    \\        $s = qr($s, 3, 7, 11, 15)
    \\        $s = qr($s, 0, 5, 10, 15)
    \\        $s = qr($s, 1, 6, 11, 12)
    \\        $s = qr($s, 2, 7, 8, 13)
    \\        $s = qr($s, 3, 4, 9, 14)
    \\        $r = $r + 1
    \\    }
    \\    echo!(($s.get(0) ?? 0.U32).to_str())
    \\    Ok({})
    \\}
;

/// Whether the attribute group `line` ends with (`#N`, before a function
/// definition's `{`) contains `alwaysinline`.
fn hasAlwaysInline(ir: []const u8, line: []const u8) bool {
    const after_params = line[(std.mem.findScalarLast(u8, line, ')') orelse return false) + 1 ..];
    var words = std.mem.tokenizeAny(u8, after_params, " ,{");
    while (words.next()) |word| {
        if (word[0] != '#') continue;
        var lines = std.mem.splitScalar(u8, ir, '\n');
        while (lines.next()) |attributes| {
            var parts = std.mem.tokenizeScalar(u8, attributes, ' ');
            if (!std.mem.eql(u8, parts.next() orelse continue, "attributes")) continue;
            if (!std.mem.eql(u8, parts.next() orelse continue, word)) continue;
            while (parts.next()) |attribute| {
                if (std.mem.eql(u8, attribute, "alwaysinline")) return true;
            }
        }
    }
    return false;
}

/// The procedure `line` defines or calls through its direct (`.fast`) symbol.
fn directSymbol(line: []const u8) ?[]const u8 {
    const start = std.mem.find(u8, line, "@roc_proc_") orelse return null;
    const end = std.mem.findScalarPos(u8, line, start, '(') orelse return null;
    const symbol = line[start..end];
    return if (std.mem.endsWith(u8, symbol, ".fast")) symbol else null;
}

fn definitionLine(ir: []const u8, symbol: []const u8) ?[]const u8 {
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        if (!std.mem.startsWith(u8, line, "define ")) continue;
        if (std.mem.eql(u8, directSymbol(line) orelse continue, symbol)) return line;
    }
    return null;
}

fn expectHelpersInlined(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(
        gpa,
        &lowered.lir_result.store,
        builtin.target,
    );
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;
    codegen.proc_symbol_mode = .local_index;
    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();
    codegen.printEntrypointModule("issue_14858", &.{}, &output.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
    const ir = output.written();

    var direct_bodies: usize = 0;
    var out_of_line_calls: usize = 0;
    // Only direct bodies are inspected: a procedure's packed function
    // (`roc_proc_N`) is an ABI adapter that calls its own direct body.
    var in_direct_body = false;
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        if (std.mem.startsWith(u8, line, "define ")) {
            in_direct_body = directSymbol(line) != null;
            if (in_direct_body) direct_bodies += 1;
            continue;
        }
        if (!in_direct_body or std.mem.find(u8, line, "call ") == null) continue;
        const callee = directSymbol(line) orelse continue;
        const definition = definitionLine(ir, callee) orelse return error.TestUnexpectedResult;
        if (!hasAlwaysInline(ir, line) and !hasAlwaysInline(ir, definition)) out_of_line_calls += 1;
    }
    try std.testing.expect(direct_bodies > 0);
    if (out_of_line_calls != 0) {
        std.debug.print("{d} calls to loop-free helpers are not inlined everywhere\n", .{out_of_line_calls});
        return error.TestUnexpectedResult;
    }
}

test "issue 14858: a speed build inlines a small loop-free helper whose only calls are List.set" {
    // The optimizing passes a linked `--opt=speed` build enables, as far as
    // the harness exposes them.
    try harness.runLoweredInspection(app, .{
        .inline_mode = .wrappers,
        .optimized_lir = true,
        .list_in_place_map = true,
        .consume_dead_boxes = true,
        .prove_ranges = true,
    }, expectHelpersInlined);
}
