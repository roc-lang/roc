//! Regression test for https://github.com/roc-lang/roc/issues/13234.
//!
//! A constant tree that a function body keeps is read in an optimized build
//! exactly as the stored constant its root would have held, from immutable
//! static data (design.md "Value-Form Expressions Stay In Their Bodies").
//! Specializing the renderer on the tree's known shape must read each list
//! inside it from static data too, not rebuild it at run time from the
//! tree's initializer; a program of many such trees would otherwise hand
//! LLVM one huge function of stack copies, which its memcpy optimization
//! handles in superlinear time.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

const app =
    \\Expr := [
    \\    Column(Str),
    \\    Add({ left : Expr, right : Expr }),
    \\    Many(List(Expr)),
    \\]
    \\
    \\ex : Expr -> Str
    \\ex = |e| match e {
    \\    Column(c) => c
    \\    Add(a) => "(${ex(a.left)} + ${ex(a.right)})"
    \\    Many(xs) => Str.join_with(xs.map(ex), ", ")
    \\}
    \\
    \\q : I64 -> { e : Expr, inputs : List(I64) }
    \\q = |x| { e: Many([Add({ left: Column("x"), right: Column("y") }), Column("dept")]), inputs: [x] }
    \\
    \\main! = |args| {
    \\    p = q(args.len().to_i64_wrap())
    \\    echo!("${ex(p.e)} ${Str.join_with(p.inputs.map(|x| x.to_str()), ",")}")
    \\    Ok({})
    \\}
;

var measured_lists: usize = 0;

/// Count the non-empty list constructions, each of which allocates, in every
/// procedure body the program runs. A static data initializer runs only at
/// compile time, to build its datum.
fn countLists(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    var lists: usize = 0;
    for (store.getProcSpecs()) |proc| {
        if (proc.is_static_initializer) continue;
        const body = proc.body.get() orelse continue;
        var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
        defer pending.deinit(std.testing.allocator);
        var visited = collections.DenseMap(lir.LIR.CFStmtId, void).init(std.testing.allocator);
        defer visited.deinit();
        try pending.append(std.testing.allocator, body);
        while (pending.pop()) |id| {
            if ((try visited.getOrPut(id)).found_existing) continue;
            const stmt = store.getCFStmt(id);
            if (stmt == .assign_list and stmt.assign_list.elems.len != 0) lists += 1;
            try lir.BodyClone.appendSuccessors(store, &pending, id, std.testing.allocator);
        }
    }
    measured_lists = lists;
}

test "issue 13234: an optimized build reads a list inside a kept constant from static data" {
    try harness.expectLirInspectionWithOptions(app, .{
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .include_internal_static_data = true,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
    }, countLists);
    // Only `inputs: [x]` is built at run time.
    try std.testing.expectEqual(@as(usize, 1), measured_lists);
}
