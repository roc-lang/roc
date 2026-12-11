//! Repro for https://github.com/roc-lang/roc/issues/13120
//!
//! A `Dec` multiplication by a literal `m / 10^k` (here `1.08`, so `m = 108`
//! and `k = 2`) is the 128-bit integer multiply `attos * m` followed by a
//! division by the small constant `10^k`, and an `I128` or `U128` division or
//! remainder by a constant is a reciprocal multiply. The LLVM backend multiplies the
//! attos by `m` for the literal factor, and emits no generic 128-bit
//! division (an `sdiv`/`udiv`/`srem`/`urem` on `i128`, which LLVM lowers to a
//! `compiler_rt` call, or a call to Roc's 128-bit division builtins) for a
//! division by a constant.
const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const harness = @import("lower_to_lir_harness.zig");

var printed_ir: std.ArrayList(u8) = .empty;

fn capture(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(
        std.testing.allocator,
        &lowered.lir_result.store,
        builtin.target,
    );
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;

    var ir: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer ir.deinit();
    codegen.printEntrypointModule("issue_13120", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
    printed_ir.clearRetainingCapacity();
    try printed_ir.appendSlice(std.testing.allocator, ir.written());
}

/// The LLVM IR of an app whose `main!` adds `expr` (an `I128`, with `a` an
/// `I128` attos value the compiler cannot see through) to a running sum.
fn irFor(comptime expr: []const u8) harness.LowerToLirHarnessError![]const u8 {
    const app =
        \\main! = |args| {
        \\    rows = U64.from_str(args.get(0) ?? "1000") ?? 1000
        \\    var $sum = 0.I128
        \\    for r in (0.U64).until(rows) {
        \\        a = (100 + (r * 37) % 100000).to_i128() * 10_000_000_000_000_000
        \\        $sum = $sum + (
    ++ expr ++
        \\)
        \\    }
        \\    echo!($sum.to_str())
        \\    Ok({})
        \\}
    ;
    try harness.runLoweredInspection(app, .{}, capture);
    return printed_ir.items;
}

/// Whether some instruction of `ir` calls a function whose name contains `name`.
fn callsFunction(ir: []const u8, name: []const u8) bool {
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        const call = std.mem.find(u8, line, "call ") orelse continue;
        if (std.mem.find(u8, line[call..], name) != null) return true;
    }
    return false;
}

/// The first generic 128-bit division or remainder instruction or call in `ir`.
fn genericI128Division(ir: []const u8) ?[]const u8 {
    const instructions = [_][]const u8{ " sdiv i128 ", " udiv i128 ", " srem i128 ", " urem i128 ", " sdiv exact i128 ", " udiv exact i128 " };
    for (instructions) |instruction| {
        if (std.mem.find(u8, ir, instruction) != null) return instruction;
    }
    for ([_][]const u8{ "div_trunc_i128", "div_trunc_u128", "rem_trunc_i128", "rem_trunc_u128", "mod_i128", "__divti3", "__udivti3", "__modti3", "__umodti3", "udivmod" }) |name| {
        if (callsFunction(ir, name)) return name;
    }
    return null;
}

/// Whether some `mul` instruction of `ir` has the integer constant `value` as
/// an operand. LLVM prints the type once, before the first operand, so the
/// constant is either that first operand (`mul i128 108, %x`) or follows a
/// comma (`mul i128 %x, 108`).
fn multipliesBy(ir: []const u8, value: []const u8) bool {
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        const mul = std.mem.find(u8, line, " = mul ") orelse continue;
        var operands = std.mem.tokenizeAny(u8, line[mul + " = mul ".len ..], " ,");
        while (operands.next()) |operand| {
            if (std.mem.eql(u8, operand, value)) return true;
        }
    }
    return false;
}

test "issue 13120: Dec multiplication by the literal 1.08 multiplies the attos by 108" {
    defer printed_ir = .empty;
    defer printed_ir.deinit(std.testing.allocator);
    const ir = try irFor("(Dec.from_attos(a) * 1.08).to_attos()");
    if (!multipliesBy(ir, "108")) {
        std.debug.print("`Dec.from_attos(a) * 1.08` emits no integer multiply of the attos by 108\n", .{});
        return error.TestUnexpectedResult;
    }
}

test "issue 13120: I128 division by the constant 100 emits no generic 128-bit division" {
    defer printed_ir = .empty;
    defer printed_ir.deinit(std.testing.allocator);
    const ir = try irFor("a * 108 // 100");
    if (genericI128Division(ir)) |division| {
        std.debug.print("`a * 108 // 100` on I128 emits a generic 128-bit division: {s}\n", .{division});
        return error.TestUnexpectedResult;
    }
}

/// The first low-level operation of `store` that divides a 128-bit integer
/// in general, or multiplies a Dec in general other than as the cold branch
/// past a literal multiplication's fast path, and whether any multiply-high
/// appears.
const LoweredArithmetic = struct {
    general: ?lir.LIR.LowLevel = null,
    multiply_high: bool = false,
};

var lowered_arithmetic: LoweredArithmetic = .{};

fn inspectArithmetic(store: *const lir.LirStore, _: *const @import("layout").Store) harness.LowerToLirHarnessError!void {
    lowered_arithmetic = .{};
    const stmts = store.getCFStmts();
    var cold_branches = std.AutoHashMap(lir.LIR.CFStmtId, void).init(std.testing.allocator);
    defer cold_branches.deinit();
    for (stmts) |stmt| {
        if (stmt == .switch_stmt and stmt.switch_stmt.default_is_cold) try cold_branches.put(stmt.switch_stmt.default_branch, {});
    }
    for (stmts, 0..) |stmt, index| {
        if (stmt != .assign_low_level) continue;
        const assign = stmt.assign_low_level;
        if (assign.op == .u128_mul_high) lowered_arithmetic.multiply_high = true;
        const result_layout = store.getLocal(assign.target).layout_idx;
        const general = switch (assign.op) {
            .num_div_by, .num_div_by_checked, .num_div_trunc_by, .num_div_trunc_by_checked, .num_rem_by, .num_rem_by_checked, .num_mod_by, .num_mod_by_checked => result_layout == .i128 or result_layout == .u128,
            .dec_mul => !cold_branches.contains(@fromBackingInt(@intCast(index))),
            else => false,
        };
        if (general and lowered_arithmetic.general == null) lowered_arithmetic.general = assign.op;
    }
}

test "issue 13120: lowering for every backend replaces 128-bit division by constants and Dec multiplication by literals" {
    const app =
        \\main! = |args| {
        \\    rows = U64.from_str(args.get(0) ?? "1000") ?? 1000
        \\    var $sum = 0.I128
        \\    var $unsigned = 0.U128
        \\    var $dec = 0.Dec
        \\    for r in (0.U64).until(rows) {
        \\        a = (100 + (r * 37) % 100000).to_i128() * 10_000_000_000_000_000
        \\        $sum = $sum + a // 100 + a % -1_000_000_007 + a.mod_by(7)
        \\        $unsigned = $unsigned + a.to_u128_wrap() // 10_000_000_000_000_000_000
        \\        $dec = $dec + Dec.from_attos(a) * 1.08 + 0.000001 * Dec.from_attos(a)
        \\    }
        \\    echo!($sum.to_str())
        \\    echo!($unsigned.to_str())
        \\    echo!($dec.to_str())
        \\    Ok({})
        \\}
    ;
    // The dev backend's lowering policy, which inlines only compiler-provided
    // wrappers; the optimized policies inline at least as much.
    try harness.expectLirInspectionWithOptions(app, .{ .inline_mode = lir.CheckedPipeline.dev_inline_mode }, inspectArithmetic);
    if (lowered_arithmetic.general) |op| {
        std.debug.print("lowering left a general {t} on a literal operand\n", .{op});
        return error.TestUnexpectedResult;
    }
    if (!lowered_arithmetic.multiply_high) {
        std.debug.print("lowering emitted no multiply-high for a division by a constant\n", .{});
        return error.TestUnexpectedResult;
    }
}
