//! Repro for https://github.com/roc-lang/roc/issues/13489
//!
//! Under the non-specializing (Boxy) lowering, a generic `push` that rebuilds
//! a record around `items.append(x)` must move the list field out of the dying
//! record parameter instead of reading it through a borrowed address and
//! retaining it, so the append sees a unique list and grows it in place. The
//! closed-record pattern is the control; the record-update and `..rest`
//! shapes take an open-row record and must lower the same way.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

fn source(comptime push: []const u8) []const u8 {
    return loopSource(push, "$r");
}

/// `source` with the loop passing `push` the record `arg`.
fn loopSource(comptime push: []const u8, comptime arg: []const u8) []const u8 {
    return "push = " ++ push ++ "\n" ++
        \\build : U64 -> U64
        \\build = |n| {
        \\    var $r = { tag: "plans", items: [] }
        \\    for _ in List.from_iter(U64.until(0, n)) {
    ++ "\n        $r = push(" ++ arg ++ ", \"Hello\")\n" ++
        \\    }
        \\    $r.items.len()
        \\}
        \\main! = |args| {
        \\    echo!(Str.inspect(build(args.len())))
        \\    Ok({})
        \\}
    ;
}

/// Fails when any reachable `push` retains a value it read through a
/// borrowed dynamic field or payload address.
fn inspect(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    var found = false;
    var retained: usize = 0;
    for (store.getProcSpecs(), 0..) |proc, index| {
        const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
        if (!std.mem.eql(u8, name, "push") and !std.mem.endsWith(u8, name, ".push")) continue;
        const body = proc.body.get() orelse continue;
        found = true;

        var borrowed = collections.DenseMap(lir.LIR.LocalId, void).init(allocator);
        defer borrowed.deinit();
        var increfs: std.ArrayList(lir.LIR.LocalId) = .empty;
        defer increfs.deinit(allocator);

        var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
        defer pending.deinit(allocator);
        var seen = collections.DenseMap(lir.LIR.CFStmtId, void).init(allocator);
        defer seen.deinit();
        try pending.append(allocator, body);
        while (pending.pop()) |id| {
            if ((try seen.getOrPut(id)).found_existing) continue;
            const stmt = store.getCFStmt(id);
            if (stmt == .incref) try increfs.append(allocator, stmt.incref.value);
            if (stmt == .dyn) {
                const op = store.stmtRow(stmt.dyn.data);
                if (op == .field_addr or op == .tag_payload_addr) {
                    if (stmt.dyn.target) |target| _ = try borrowed.getOrPut(target);
                }
            }
            try lir.BodyClone.appendSuccessors(store, &pending, id, allocator);
        }
        for (increfs.items) |value| {
            if (borrowed.get(value) != null) retained += 1;
        }
    }
    try std.testing.expect(found);
    if (retained != 0) std.debug.print("`push` retains {d} borrowed field read(s) before appending\n", .{retained});
    try std.testing.expectEqual(@as(usize, 0), retained);
}

test "issue 13489 boxy push on a closed record pattern moves the list out" {
    try harness.expectLirInspectionWithOptions(
        source("|{ tag, items }, x| { tag, items: items.append(x) }"),
        .{ .specialization_strategy = .boxy },
        inspect,
    );
}

test "issue 13489 boxy push via record update on an open row moves the list out" {
    try harness.expectLirInspectionWithOptions(
        source("|r, x| { ..r, items: r.items.append(x) }"),
        .{ .specialization_strategy = .boxy },
        inspect,
    );
}

test "issue 13489 boxy push onto a list held in a pattern's rest moves the list out" {
    try harness.expectLirInspectionWithOptions(
        loopSource("|{ count: _, ..rest }, x| { ..rest, items: rest.items.append(x) }", "{ count: 1.U64, tag: $r.tag, items: $r.items }"),
        .{ .specialization_strategy = .boxy },
        inspect,
    );
}
