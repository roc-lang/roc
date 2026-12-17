//! Repro for https://github.com/roc-lang/roc/issues/13702
//!
//! `advance` takes the whole record but reads only `s.tick`, so passing `s`
//! to it must not retain `s.bytes`. The list handed to `List.set` therefore
//! stays unique and is updated in place. This holds regardless of how large
//! `advance`'s body is: the trailing `+ 0` must not change whether the list is
//! retained before `List.set`.
const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = collections.GuardedList;

fn source(comptime advance_result: []const u8) []const u8 {
    return
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\advance = |s| {
    \\    x = s.tick + 1
    \\
    ++ "    " ++ advance_result ++ "\n" ++
        \\}
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    s = { bytes: List.repeat(n.to_u8_wrap(), 98304), tick: n }
        \\    bytes = s.bytes.set(1, 3)?
        \\    tick = advance(s)
        \\    echo!("${bytes.get(1)?.to_str()}/${tick.to_str()}")
        \\    Ok({})
        \\}
    ;
}

/// Fails when any reachable statement increfs a local that is later passed as
/// `List.set`'s list argument.
fn expectListSetListNotRetained(
    store: *const lir.LirStore,
    _: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    var set_lists = collections.DenseMap(lir.LIR.LocalId, void).init(allocator);
    defer set_lists.deinit();
    var increfs: std.ArrayList(lir.LIR.LocalId) = .empty;
    defer increfs.deinit(allocator);

    var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
    defer pending.deinit(allocator);
    var seen = collections.DenseMap(lir.LIR.CFStmtId, void).init(allocator);
    defer seen.deinit();
    for (store.getProcSpecs()) |proc| {
        if (proc.body.get()) |body| try pending.append(allocator, body);
    }
    while (pending.pop()) |id| {
        if ((try seen.getOrPut(id)).found_existing) continue;
        const stmt = store.getCFStmt(id);
        if (stmt == .incref) try increfs.append(allocator, stmt.incref.value);
        if (stmt == .assign_low_level and stmt.assign_low_level.op == .list_set) {
            const args = store.getLocalSpan(stmt.assign_low_level.args);
            _ = try set_lists.getOrPut(GuardedList.at(args, 0));
        }
        try lir.BodyClone.appendSuccessors(store, &pending, id, allocator);
    }

    var retained: usize = 0;
    for (increfs.items) |value| {
        if (set_lists.get(value) != null) retained += 1;
    }
    try std.testing.expect(set_lists.count() > 0);
    if (retained != 0) std.debug.print("{d} incref(s) of List.set's list argument\n", .{retained});
    try std.testing.expectEqual(@as(usize, 0), retained);
}

test "issue 13702: a helper reading only tick does not retain the list before List.set" {
    try harness.expectLirInspectionWithOptions(
        source("x |> pad |> pad |> pad |> pad |> pad"),
        .{ .inline_mode = .wrappers },
        expectListSetListNotRetained,
    );
}

test "issue 13702: a trailing + 0 in the helper does not retain the list before List.set" {
    try harness.expectLirInspectionWithOptions(
        source("(x |> pad |> pad |> pad |> pad |> pad) + 0"),
        .{ .inline_mode = .wrappers },
        expectListSetListNotRetained,
    );
}
