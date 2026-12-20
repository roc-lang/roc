//! Under `.boxy`, a `List.map` whose item types are open keeps its in-place
//! branch, and its reuse check takes both item descriptors (design.md, the
//! `List.map` reuse decision).
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\main! = |args| {
    \\    lens = args.map(|arg| arg.count_utf8_bytes())
    \\    match lens.len() {
    \\        0 => Err(Exit(1))
    \\        _ => Ok({})
    \\    }
    \\}
;

fn countReuseChecks(store: *const lir.LirStore) error{TestUnexpectedResult}!usize {
    var checks: usize = 0;
    for (0..store.cfStmtCount()) |index| {
        const stmt = store.getCFStmt(@fromBackingInt(@intCast(index)));
        if (stmt != .assign_low_level or stmt.assign_low_level.op != .list_map_can_reuse) continue;
        if (!store.stmtRowOrDefault(stmt.assign_low_level.extra).dyn_elem_desc) continue;
        const args = store.getLocalSpan(stmt.assign_low_level.args);
        if (collections.GuardedList.borrowLen(args) != 3) return error.TestUnexpectedResult;
        checks += 1;
    }
    return checks;
}

fn expectReuseCheck(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    try std.testing.expect(try countReuseChecks(store) >= 1);
}

fn expectNoReuseCheck(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    try std.testing.expectEqual(@as(usize, 0), try countReuseChecks(store));
}

test "a generic List.map compares its item descriptors before reusing its input" {
    for ([_]@import("base").target.TargetUsize{ .u32, .u64 }) |width| {
        try harness.expectLirInspectionWithOptions(source, .{ .specialization_strategy = .boxy, .target_usize = width, .list_in_place_map = true }, expectReuseCheck);
    }
}

test "a generic List.map has no reuse check when in-place maps are off" {
    try harness.expectLirInspectionWithOptions(source, .{ .specialization_strategy = .boxy }, expectNoReuseCheck);
}
