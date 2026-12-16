//! Regression test for issue #13472.

const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");

const harness = @import("lower_to_lir_harness.zig");

/// `walk` is self-tail-recursive, so it runs as a loop whose `phase` lives in
/// a loop-carried slot. On success each `Run` arm wraps `load`'s 520-byte `Ok`
/// payload in `Run(…)` and hands it to the next iteration as `phase`.
const app_body =
    \\load = |v, n| match n {
    \\    0 => Ok(A(v))
    \\    5 => Err(Rejected)
    \\    _ => Ok(match load(v, n - 1)? { A(x) => B(x) B(x) => A(x) })
    \\}
    \\
    \\walk = |v, phase, n| {
    \\    if n == 0 { return Ok(phase) }
    \\    walk(v, match phase {
    \\        Fetch => Run(load(v, n)?)
    \\        Run(A(x)) => Run(load(x, n)?)
    \\        Run(B(_)) => Fetch
    \\    }, n - 1)
    \\}
    \\
    \\quad = |x| (x, x, x, x)
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    echo!(Str.inspect(walk(quad(quad(quad(n))), Fetch, n)))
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

/// A function definition in textual IR, with its name as it appears after
/// `@` and its parameter list.
const Function = struct { name: []const u8, params: []const u8, body: []const u8 };

fn fastFunctions(gpa: std.mem.Allocator, ir: []const u8) std.mem.Allocator.Error![]Function {
    var functions: std.ArrayList(Function) = .empty;
    errdefer functions.deinit(gpa);
    var rest = ir;
    while (std.mem.find(u8, rest, "\ndefine ")) |define| {
        rest = rest[define + 1 ..];
        const name_start = std.mem.findScalar(u8, rest, '@').? + 1;
        const name_end = name_start + std.mem.findScalar(u8, rest[name_start..], '(').?;
        const body_start = std.mem.findScalar(u8, rest, '{').?;
        const body_end = body_start + std.mem.find(u8, rest[body_start..], "\n}").?;
        const function = Function{ .name = rest[name_start..name_end], .params = rest[name_end..body_start], .body = rest[body_start..body_end] };
        rest = rest[body_end..];
        if (!std.mem.endsWith(u8, std.mem.trim(u8, function.name, "\""), ".fast")) continue;
        try functions.append(gpa, function);
    }
    return functions.toOwnedSlice(gpa);
}

fn callsItself(function: Function) bool {
    var buf: [256]u8 = undefined;
    const pattern = std.fmt.bufPrint(&buf, "@{s}(", .{function.name}) catch return false;
    return std.mem.count(u8, function.body, pattern) > 0;
}

/// The operand after the last space of `arg`, without a trailing `)`.
fn operandOf(arg: []const u8) []const u8 {
    const trimmed = std.mem.trim(u8, arg, " ");
    const start = if (std.mem.findScalarLast(u8, trimmed, ' ')) |space| space + 1 else 0;
    return std.mem.trimEnd(u8, trimmed[start..], ")");
}

fn isAlloca(body: []const u8, operand: []const u8) bool {
    var buf: [256]u8 = undefined;
    const alloca = std.fmt.bufPrint(&buf, "\n  {s} = alloca ", .{operand}) catch return false;
    return std.mem.find(u8, body, alloca) != null;
}

/// Whether some call of `load` in `body` passes `operand` as an argument:
/// `walk`'s `Run(A(x))` arm passes `x`, which is the start of the slot the
/// iteration reads `phase` from.
fn passedToLoad(body: []const u8, load_call: []const u8, operand: []const u8) bool {
    var lines = std.mem.splitScalar(u8, body, '\n');
    while (lines.next()) |line| {
        const call = std.mem.find(u8, line, load_call) orelse continue;
        var args = std.mem.splitSequence(u8, line[call + load_call.len ..], ", ");
        _ = args.next(); // the result
        while (args.next()) |arg| {
            if (std.mem.eql(u8, operandOf(arg), operand)) return true;
        }
    }
    return false;
}

/// The operand of the parameter through which `function` writes its result,
/// if it has one.
fn resultPointer(function: Function) ?[]const u8 {
    const sret = std.mem.find(u8, function.params, "sret(") orelse return null;
    const after = function.params[sret..];
    const type_end = std.mem.find(u8, after, ") ") orelse return null;
    const operand = after[type_end + 2 ..];
    const operand_end = std.mem.findAny(u8, operand, ",)") orelse return null;
    return operand[0..operand_end];
}

const Copy = struct { dst: []const u8, src: []const u8 };

fn copyOn(line: []const u8) ?Copy {
    const start = std.mem.find(u8, line, "@llvm.memcpy.p0.p0.i64(") orelse return null;
    var args = std.mem.splitSequence(u8, line[start + "@llvm.memcpy.p0.p0.i64(".len ..], ", ");
    const dst = operandOf(args.next() orelse return null);
    const src = operandOf(args.next() orelse return null);
    return .{ .dst = dst, .src = src };
}

/// Counts, in every procedure that calls `load`, each slot that a copy of
/// `load`'s result fills and that is then itself copied into the slot the
/// next iteration reads `phase` from: a staging copy of the same bytes.
fn expectLoadPayloadCopiedOnce(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) harness.LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(gpa, &lowered.lir_result.store, builtin.target);
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;

    var ir: std.Io.Writer.Allocating = .init(gpa);
    defer ir.deinit();
    codegen.printEntrypointModule("issue_13472", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };

    const functions = try fastFunctions(gpa, ir.written());
    defer gpa.free(functions);

    // `load` is the only procedure that calls itself.
    var load: ?Function = null;
    for (functions) |function| {
        if (!callsItself(function)) continue;
        try std.testing.expect(load == null);
        load = function;
    }
    const load_name = (load orelse return error.TestUnexpectedResult).name;
    var call_buf: [256]u8 = undefined;
    const load_call = std.fmt.bufPrint(&call_buf, "call fastcc void @{s}(", .{load_name}) catch return error.TestUnexpectedResult;

    var load_calls: usize = 0;
    var staged_copies: usize = 0;
    for (functions) |function| {
        if (std.mem.eql(u8, function.name, load_name)) continue;
        var lines = std.mem.splitScalar(u8, function.body, '\n');
        while (lines.next()) |line| {
            const call = std.mem.find(u8, line, load_call) orelse continue;
            load_calls += 1;
            var args = std.mem.splitSequence(u8, line[call + load_call.len ..], ", ");
            const result = operandOf(args.next() orelse return error.TestUnexpectedResult);

            var from_result = std.mem.splitScalar(u8, function.body, '\n');
            while (from_result.next()) |first_line| {
                const first = copyOn(first_line) orelse continue;
                if (!std.mem.eql(u8, first.src, result)) continue;
                var onward = std.mem.splitScalar(u8, function.body, '\n');
                while (onward.next()) |second_line| {
                    const second = copyOn(second_line) orelse continue;
                    if (!std.mem.eql(u8, second.src, first.dst)) continue;
                    if (!isAlloca(function.body, second.dst)) continue;
                    if (!passedToLoad(function.body, load_call, second.dst)) continue;
                    std.debug.print(
                        "{s}: load's result {s} is copied into {s}, which is copied again into {s}\n",
                        .{ function.name, result, first.dst, second.dst },
                    );
                    staged_copies += 1;
                }
            }
        }
    }
    try std.testing.expect(load_calls > 0);
    try std.testing.expectEqual(@as(usize, 0), staged_copies);
}

test "issue 13472: load's Ok payload reaches walk's next phase slot in one copy" {
    // Repro for https://github.com/roc-lang/roc/issues/13472.
    //
    // At `--opt=speed`, `walk`'s `Run(load(…)?)` arms must copy `load`'s
    // payload from `load`'s result slot straight into the slot the next
    // iteration reads `phase` from. Copying it into a temporary first and then
    // copying the temporary into the phase slot moves the same 520 bytes twice.
    try harness.runLoweredInspection(app_body, speed_options, expectLoadPayloadCopiedOnce);
}

/// Counts, in every procedure that calls `load` and loops, each copy into its
/// result pointer from the stack slot the loop keeps `phase` in, which the
/// loop passes to `load`: `walk`'s exit returning `Ok(phase)` copies `phase`
/// out of it. Copying `load`'s result into `phase` each iteration is the
/// loop's one copy of the payload, wherever `phase` lives.
fn expectPhaseReturnedInPlace(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) harness.LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(gpa, &lowered.lir_result.store, builtin.target);
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;

    var ir: std.Io.Writer.Allocating = .init(gpa);
    defer ir.deinit();
    codegen.printEntrypointModule("issue_13472", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };

    const functions = try fastFunctions(gpa, ir.written());
    defer gpa.free(functions);

    var load: ?Function = null;
    for (functions) |function| {
        if (!callsItself(function)) continue;
        try std.testing.expect(load == null);
        load = function;
    }
    const load_name = (load orelse return error.TestUnexpectedResult).name;
    var call_buf: [256]u8 = undefined;
    const load_call = std.fmt.bufPrint(&call_buf, "call fastcc void @{s}(", .{load_name}) catch return error.TestUnexpectedResult;

    var loops: usize = 0;
    var copies_out: usize = 0;
    for (functions) |function| {
        if (std.mem.eql(u8, function.name, load_name)) continue;
        if (std.mem.find(u8, function.body, load_call) == null) continue;
        // The loop's header merges `n` from the entry and the back edge.
        if (std.mem.find(u8, function.body, " = phi ") == null) continue;
        loops += 1;
        const result = resultPointer(function) orelse return error.TestUnexpectedResult;
        var lines = std.mem.splitScalar(u8, function.body, '\n');
        while (lines.next()) |line| {
            const copy = copyOn(line) orelse continue;
            if (!std.mem.eql(u8, copy.dst, result) or !isAlloca(function.body, copy.src)) continue;
            if (!passedToLoad(function.body, load_call, copy.src)) continue;
            std.debug.print("{s}: slot {s} is copied into the result pointer {s}\n", .{ function.name, copy.src, result });
            copies_out += 1;
        }
    }
    try std.testing.expect(loops > 0);
    try std.testing.expectEqual(@as(usize, 0), copies_out);
}

test "issue 13472: walk's loop returns Ok(phase) without copying phase out of its slot" {
    // At `--opt=speed`, `walk` runs as a loop that keeps `phase` in a stack
    // slot and, on exit, builds `Ok(phase)` in the caller's result storage,
    // copying `phase` there. Keeping `phase` in the result storage for the
    // whole loop makes that copy unnecessary.
    try harness.runLoweredInspection(app_body, speed_options, expectPhaseReturnedInPlace);
}
