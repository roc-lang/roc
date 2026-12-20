//! A `for` loop over a constant list literal runs as fast as the statements it
//! stands for written out one per item. LLVM fully unrolls such a loop on its
//! own; what it needs from Roc is the list's items, to fold each item's load
//! and the `match` on it, and no release of the list each time the loop runs.
const std = @import("std");
const builtin = @import("builtin");
const layout = @import("layout");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const harness = @import("lower_to_lir_harness.zig");

const app =
    \\State : { a : U64, b : U64, c : U64, d : U64 }
    \\Choice : [A, B, C, D]
    \\
    \\update : State, Choice -> State
    \\update = |s, choice| match choice {
    \\    A => { ..s, a: s.a.plus_wrap(1).bitwise_xor(0x9E3779B97F4A7C15) }
    \\    B => { ..s, b: s.b.plus_wrap(3).bitwise_xor(0xBF58476D1CE4E5B9) }
    \\    C => { ..s, c: s.c.plus_wrap(5).bitwise_xor(0x94D049BB133111EB) }
    \\    D => { ..s, d: s.d.plus_wrap(7).bitwise_xor(0xD6E8FEB86659FD93) }
    \\}
    \\
    \\sweep : State -> State
    \\sweep = |s| {
    \\    var $current = s
    \\    for choice in [A, B, C, D] {
    \\        $current = update($current, choice)
    \\    }
    \\    $current
    \\}
    \\
    \\run : State, U64 -> State
    \\run = |s, count| {
    \\    var $current = s
    \\    var $left = count
    \\    while $left > 0 {
    \\        $current = sweep($current)
    \\        $left = $left - 1
    \\    }
    \\    $current
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    echo!(Str.inspect(run({ a: n, b: n, c: n, d: n }, n)))
    \\    Ok({})
    \\}
;

fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;

    // The constant list is image data wherever the loop carries it, so
    // nothing retains or releases it.
    var list_layout: ?layout.Idx = null;
    for (store.getCFStmts()) |stmt| {
        if (stmt != .assign_literal or stmt.assign_literal.value != .static_data) continue;
        const layout_idx = store.localLayout(stmt.assign_literal.target);
        if (list_layout) |seen| try std.testing.expectEqual(seen, layout_idx);
        list_layout = layout_idx;
    }
    try std.testing.expect(list_layout != null);
    for (0..store.procSpecCount()) |index| {
        const body = store.getProcSpecImmediate(@fromBackingInt(@intCast(index))).body.get() orelse continue;
        var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, std.testing.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            const counted = if (stmt == .incref)
                stmt.incref.value
            else if (stmt == .decref)
                stmt.decref.value
            else if (stmt == .decref_if_initialized)
                stmt.decref_if_initialized.value
            else
                continue;
            try std.testing.expect(store.localLayout(counted) != list_layout.?);
        }
    }

    // The list's items are an `available_externally` constant LLVM can fold
    // from, rather than an opaque external symbol.
    const exports = try harness.staticDataExports(lowered);
    defer harness.freeStaticDataExports(exports);
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(std.testing.allocator, store, builtin.target);
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;
    try codegen.setStaticDataExports(exports);
    var ir: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer ir.deinit();
    codegen.printEntrypointModule("issue_12858", &.{}, &ir.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
    try std.testing.expect(std.mem.find(u8, ir.written(), " = available_externally constant ") != null);
    try std.testing.expect(std.mem.find(u8, ir.written(), " = external global ") == null);
}

test "issue 12858: a loop over a constant list never releases it and shows LLVM its items" {
    // Lowered as an optimized build lowers it, into the output it links.
    try harness.runLoweredInspection(app, .{ .inline_mode = .wrappers, .include_internal_static_data = true }, inspect);
}
