//! Regression test for issue #13094.

const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");

const harness = @import("lower_to_lir_harness.zig");

/// `walk` recurses once per tree level. In its `Branch` arm it builds each
/// placed child with a record update that is copied whole into the appended
/// list element, and it reads the result of the always-inlined `Out.make`
/// around an out-of-line RC call. Both of those `Out`-sized slots survive SROA
/// and are held across out-of-line calls, so unless they are scoped with
/// `llvm.lifetime.start` / `llvm.lifetime.end` LLVM keeps each one for the
/// whole activation and `walk`'s frame holds slots that are never live at the
/// same time.
const app_body =
    \\Tree := {
    \\    tag : [Branch, Leaf(Str)],
    \\    kids : List(Tree),
    \\    p : Props,
    \\}.{
    \\    props : () -> Props
    \\    props = || { f0: 0, f1: 0, f2: A, f3: A, f4: 0, f5: 0, f6: 0, f7: 16, f8: "", f9: "", f10: Bool.False }
    \\
    \\    branch : List(Tree) -> Tree
    \\    branch = |ks| { tag: Branch, kids: ks, p: Tree.props() }
    \\
    \\    leaf : Str -> Tree
    \\    leaf = |s| { tag: Leaf(s), kids: [], p: Tree.props() }
    \\
    \\    with_f0 : Tree, F32 -> Tree
    \\    with_f0 = |t, v| { ..t, p: { ..t.p, f0: v } }
    \\}
    \\
    \\Props : {
    \\    f0 : F32,
    \\    f1 : F32,
    \\    f2 : [A, B(F32), C],
    \\    f3 : [A, B(F32), C],
    \\    f4 : U32,
    \\    f5 : U32,
    \\    f6 : F32,
    \\    f7 : F32,
    \\    f8 : Str,
    \\    f9 : Str,
    \\    f10 : Bool,
    \\}
    \\
    \\Out := { x : F32, y : F32, w : F32, h : F32, s : Str, tree : Tree, kids : List(Out) }.{
    \\    make : Tree, F32, F32 -> Out
    \\    make = |t, w, h| { x: 0, y: 0, w, h, s: "", tree: t, kids: [] }
    \\
    \\    walk : Tree, F32 -> Out
    \\    walk = |t, max_w| {
    \\        p = t.p.f0
    \\        match t.tag {
    \\            Leaf(s) => Out.make(t, 8 * s.to_utf8().len().to_f32(), t.p.f7)
    \\            Branch => {
    \\                outs = t.kids.map(|k| Out.walk(k, max_w - 2 * p))
    \\                var $y = p
    \\                var $w = 0.0.F32
    \\                var $acc = []
    \\                for o in outs {
    \\                    $acc = $acc.append({ ..o, x: p, y: $y })
    \\                    $y = $y + o.h + t.p.f1
    \\                    $w = if o.w > $w o.w else $w
    \\                }
    \\                { ..Out.make(t, $w + 2 * p, $y + p), kids: $acc }
    \\            }
    \\        }
    \\    }
    \\}
    \\
    \\main! = |args| {
    \\    n = U64.from_str(args.last() ?? "10") ?? 10
    \\    var $t = Tree.leaf("x")
    \\    var $i = 0.U64
    \\    while $i < n {
    \\        $t = Tree.branch([$t]).with_f0(1)
    \\        $i = $i + 1
    \\    }
    \\    o = Out.walk($t, 1000)
    \\    echo!(o.w.to_str())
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

/// A function definition in textual IR, with its name as it appears after `@`
/// (quoted on targets whose symbols need it, such as Mach-O's `"\01_roc__…"`).
const Function = struct { name: []const u8, signature: []const u8, body: []const u8 };

/// The only fast-convention Roc procedure in `ir` that calls itself.
fn findSelfRecursiveProc(ir: []const u8) ?Function {
    var found: ?Function = null;
    var rest = ir;
    while (std.mem.find(u8, rest, "\ndefine ")) |define| {
        rest = rest[define + 1 ..];
        const name_start = std.mem.findScalar(u8, rest, '@').? + 1;
        const name_end = name_start + std.mem.findScalar(u8, rest[name_start..], '(').?;
        const body_start = std.mem.findScalar(u8, rest, '{').?;
        const body_end = body_start + std.mem.find(u8, rest[body_start..], "\n}").?;
        const function = Function{
            .name = rest[name_start..name_end],
            .signature = rest[0..body_start],
            .body = rest[body_start..body_end],
        };
        rest = rest[body_end..];
        if (!std.mem.endsWith(u8, std.mem.trim(u8, function.name, "\""), ".fast")) continue;
        var buf: [256]u8 = undefined;
        const pattern = std.fmt.bufPrint(&buf, "@{s}(", .{function.name}) catch continue;
        if (std.mem.count(u8, function.body, pattern) == 0) continue;
        if (found != null) return null;
        found = function;
    }
    return found;
}

/// The operand after the last space of `arg`, without a trailing `)`.
fn operandOf(arg: []const u8) []const u8 {
    const trimmed = std.mem.trim(u8, arg, " ");
    const start = if (std.mem.findScalarLast(u8, trimmed, ' ')) |space| space + 1 else 0;
    return std.mem.trimEnd(u8, trimmed[start..], ")");
}

fn isAllocaOf(body: []const u8, operand: []const u8, bytes: usize) bool {
    var buf: [256]u8 = undefined;
    const alloca = std.fmt.bufPrint(&buf, "\n  {s} = alloca i8,i32 {d},", .{ operand, bytes }) catch return false;
    return std.mem.find(u8, body, alloca) != null;
}

fn isAlloca(body: []const u8, operand: []const u8) bool {
    var buf: [256]u8 = undefined;
    const alloca = std.fmt.bufPrint(&buf, "\n  {s} = alloca ", .{operand}) catch return false;
    return std.mem.find(u8, body, alloca) != null;
}

/// Whether `slot` is bracketed by lifetime markers; prints what is missing.
fn isBracketed(body: []const u8, slot: []const u8, what: []const u8) error{TestUnexpectedResult}!bool {
    var buf: [256]u8 = undefined;
    var bracketed = true;
    inline for (.{ "start", "end" }) |kind| {
        const marker = std.fmt.bufPrint(&buf, "@llvm.lifetime." ++ kind ++ ".p0(ptr {s})", .{slot}) catch return error.TestUnexpectedResult;
        if (std.mem.find(u8, body, marker) == null) {
            std.debug.print("walk's {s} slot {s} has no llvm.lifetime.{s}\n", .{ what, slot, kind });
            bracketed = false;
        }
    }
    return bracketed;
}

fn expectHeldOutSlotsHaveLifetimes(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
) harness.LowerToLirHarnessError!void {
    // The host, plus a Mach-O target whose quoted symbol names every host
    // checks too.
    const mach_o = std.zig.system.resolveTargetQuery(std.testing.io, .{ .cpu_arch = .aarch64, .os_tag = .macos }) catch return error.TestUnexpectedResult;
    for ([_]std.Target{ builtin.target, mach_o }) |target| try expectHeldOutSlotsHaveLifetimesFor(lowered, target);
}

fn expectHeldOutSlotsHaveLifetimesFor(
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    target: std.Target,
) harness.LowerToLirHarnessError!void {
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(
        std.testing.allocator,
        &lowered.lir_result.store,
        target,
    );
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;

    var ir: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer ir.deinit();
    codegen.printEntrypointModule("issue_13094", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };

    const walk = findSelfRecursiveProc(ir.written()) orelse return error.TestUnexpectedResult;
    // `walk` returns an `Out` through its result pointer.
    const sret = "sret([";
    const sret_start = (std.mem.find(u8, walk.signature, sret) orelse return error.TestUnexpectedResult) + sret.len;
    const words_end = sret_start + (std.mem.find(u8, walk.signature[sret_start..], " x i64])") orelse return error.TestUnexpectedResult);
    const out_bytes = 8 * (std.fmt.parseInt(usize, walk.signature[sret_start..words_end], 10) catch return error.TestUnexpectedResult);

    var buf: [256]u8 = undefined;
    const self_call = std.fmt.bufPrint(&buf, "@{s}(", .{walk.name}) catch return error.TestUnexpectedResult;
    const whole_out = std.fmt.allocPrint(std.testing.allocator, ", i64 {d}, i1 false)", .{out_bytes}) catch return error.OutOfMemory;
    defer std.testing.allocator.free(whole_out);

    var unbracketed: usize = 0;
    var lines = std.mem.splitScalar(u8, walk.body, '\n');
    while (lines.next()) |line| {
        // The record update `{ ..o, x: p, y: $y }`: an `Out` slot copied whole
        // into the appended list element.
        if (std.mem.find(u8, line, "@llvm.memcpy.p0.p0.i64(") != null and std.mem.endsWith(u8, line, whole_out)) {
            var args = std.mem.splitSequence(u8, line[std.mem.find(u8, line, "(").? + 1 ..], ", ");
            const dst = operandOf(args.next().?);
            const src = operandOf(args.next().?);
            if (isAllocaOf(walk.body, src, out_bytes) and !isAlloca(walk.body, dst) and !std.mem.eql(u8, dst, "%0")) {
                if (!try isBracketed(walk.body, src, "record update")) unbracketed += 1;
            }
            continue;
        }
        // `Out.make(t, …)`'s result in the `Branch` arm: an `Out` slot another
        // procedure fills, whose fields `walk` reads piecewise afterwards.
        const call = std.mem.find(u8, line, "call fastcc void @") orelse continue;
        if (std.mem.find(u8, line[call..], "roc__") == null) continue;
        if (std.mem.find(u8, line, self_call) != null) continue;
        const paren = call + (std.mem.findScalar(u8, line[call..], '(') orelse continue);
        var args = std.mem.splitSequence(u8, line[paren + 1 ..], ", ");
        const result = operandOf(args.next() orelse continue);
        if (!isAllocaOf(walk.body, result, out_bytes)) continue;
        var copy_buf: [256]u8 = undefined;
        const copied_whole = std.fmt.bufPrint(&copy_buf, "ptr align 8 {s}{s}", .{ result, whole_out }) catch return error.TestUnexpectedResult;
        if (std.mem.find(u8, walk.body, copied_whole) != null) continue;
        if (!try isBracketed(walk.body, result, "Out.make result")) unbracketed += 1;
    }
    try std.testing.expectEqual(@as(usize, 0), unbracketed);
}

test "issue 13094: walk's Out slots held across out-of-line calls carry lifetime markers" {
    // Repro for https://github.com/roc-lang/roc/issues/13094.
    //
    // At `--opt=speed`, `walk`'s record-update slot and the slot holding the
    // inlined `Out.make` result in the `Branch` arm survive SROA and are each
    // held across out-of-line calls. Each must be bracketed by
    // `llvm.lifetime.start` / `llvm.lifetime.end` so LLVM's stack coloring can
    // overlap them with `walk`'s other `Out`-sized slots, whose live ranges
    // never overlap theirs.
    try harness.runLoweredInspection(app_body, speed_options, expectHeldOutSlotsHaveLifetimes);
}
