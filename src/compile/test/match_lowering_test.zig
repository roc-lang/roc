//! LIR-shape and statement-count tests for the decision-tree match compiler
//! (src/postcheck/match_tree.zig):
//!
//! - An N-branch tag match on one scrutinee lowers to exactly ONE multiway
//!   `switch_stmt` with ONE discriminant read.
//! - The PR 9707 list-match family grows linearly in statement count.
//! - Guard, string, list, and nominal matches pass ARC certification (the
//!   harness runs the certifier).

const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");

const harness = @import("lower_to_lir_harness.zig");
const expectLowersToLir = harness.expectLowersToLir;
const expectDeterministicLir = harness.expectDeterministicLir;
const expectLirInspection = harness.expectLirInspection;

test "issue 13268: Boxy match defines the zero-sized payload it passes through" {
    try harness.expectLirInspectionWithOptions(
        \\map_ok : Try(Bool, [Bad]) -> Try(Str, [Bad])
        \\map_ok = |result| match result {
        \\    Ok(x) => Ok(if x "one" else "many")
        \\    Err(e) => Err(e)
        \\}
        \\main! = |args| {
        \\    n = args.len()
        \\    echo!(Str.inspect(map_ok(if n == 0 Err(Bad) else Ok(n == 1))))
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .boxy }, checkMapOkOperands);
}

fn markDefined(defined: []bool, local: lir.LIR.LocalId) void {
    defined[@backingInt(local)] = true;
}

test "issue 13268: a zero-sized payload used twice is defined before binding" {
    try harness.expectLirInspectionWithOptions(
        \\map_ok : Try(Bool, [Bad]) -> Try(Bool, ([Bad], [Bad]))
        \\map_ok = |result| match result {
        \\    Ok(x) => Ok(x)
        \\    Err(e) => Err((e, e))
        \\}
        \\main! = |args| {
        \\    echo!(Str.inspect(map_ok(if args.is_empty() Err(Bad) else Ok(True))))
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .boxy }, checkMapOkOperands);
}

fn checkMapOkOperands(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    for (store.getProcSpecs(), 0..) |proc, index| {
        const id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
        const name = store.procDebugName(id) orelse continue;
        if (!std.mem.eql(u8, name, "map_ok") and !std.mem.endsWith(u8, name, ".map_ok")) continue;

        // Inspect only this procedure, not other matches in reachable builtins.
        // A valid lowering may eliminate the payload read altogether.
        const defined = try gpa.alloc(bool, store.localCount());
        defer gpa.free(defined);
        @memset(defined, false);
        const reads = try gpa.alloc(u32, store.localCount());
        defer gpa.free(reads);
        @memset(reads, 0);
        const args = store.getLocalSpan(proc.args);
        for (0..args.len) |i| markDefined(defined, collections.GuardedList.at(args, i));
        var walk = try lir.BodyClone.ReachableStmts.init(store, proc.body.get().?);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .init_uninitialized) lir.BodyClone.forEachStmtDef(store, stmt, defined, markDefined);
            lir.BodyClone.countStmtReads(store, reads, stmt);
        }
        for (reads, defined, 0..) |count, has_def, i| {
            if (count == 0 or has_def) continue;
            var dump = std.Io.Writer.Allocating.init(gpa);
            defer dump.deinit();
            try lir.DebugPrint.writeProc(gpa, store, layouts, id, &dump.writer);
            std.debug.print("{s} reads l{d} without a definition:\n{s}", .{ name, i, dump.written() });
            return error.TestUnexpectedResult;
        }
        return;
    }
    return error.TestUnexpectedResult;
}

const six_tag_match_app =
    \\Color := [Red, Green, Blue, Yellow, Purple, Orange]
    \\
    \\rank : Color -> I64
    \\rank = |c| match c {
    \\    Red => 1
    \\    Green => 2
    \\    Blue => 3
    \\    Yellow => 4
    \\    Purple => 5
    \\    Orange => 6
    \\}
    \\
    \\main! : List(Str) => Try({}, [Exit(I8), ..])
    \\main! = |args| {
    \\    # Depend on args so the match stays runtime code instead of being
    \\    # hoisted as a compile-time constant.
    \\    colors : List(Color)
    \\    colors = if List.len(args) > 100 { [Red] } else { [Red, Green, Blue, Yellow, Purple, Orange] }
    \\    echo!(Str.inspect(List.map(colors, rank)))
    \\    Ok({})
    \\}
;

var counted_multiway_switches: usize = 0;
var counted_total_stmts: usize = 0;

fn countShapes(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    counted_multiway_switches = 0;
    counted_total_stmts = store.cf_stmts.len();
    for (0..store.cf_stmts.len()) |i| {
        const stmt = store.cf_stmts.get(i);
        if (stmt == .switch_stmt) {
            if (stmt.switch_stmt.branches.len >= 5) counted_multiway_switches += 1;
        }
    }
}

/// For every proc containing a >= 5-case switch (the `rank` specializations),
/// assert the proc reads exactly one discriminant: one multiway dispatch per
/// match, one read per tested position.
fn checkRankProcShape(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    var found_multiway_proc = false;
    for (store.getProcSpecs()) |proc| {
        const body = proc.body.get() orelse continue;
        var work = std.ArrayList(lir.LIR.CFStmtId).empty;
        defer work.deinit(store.allocator);
        var visited = collections.DenseMap(lir.LIR.CFStmtId, void).init(store.allocator);
        defer visited.deinit();
        try work.append(store.allocator, body);

        var has_multiway_switch = false;
        var discriminant_count: usize = 0;
        while (work.pop()) |stmt_id| {
            const entry = try visited.getOrPut(stmt_id);
            if (entry.found_existing) continue;
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .switch_stmt and stmt.switch_stmt.branches.len >= 5) has_multiway_switch = true;
            if (stmt == .assign_ref and stmt.assign_ref.op.kind == .discriminant) discriminant_count += 1;
            try lir.BodyClone.appendSuccessors(store, &work, stmt_id, store.allocator);
        }

        if (has_multiway_switch) {
            found_multiway_proc = true;
            try std.testing.expectEqual(@as(usize, 1), discriminant_count);
        }
    }
    try std.testing.expect(found_multiway_proc);
}

test "an N-branch tag match lowers to one multiway switch with one discriminant read" {
    try expectLirInspection(six_tag_match_app, countShapes);
    // The only match with >= 6 same-scrutinee tag branches in the whole
    // program (app, echo platform wrapper, and reachable builtins) is `rank`:
    // the closed 6-variant union lowers to one 5-branch switch whose default
    // is the last arm (checker-verdict exhaustiveness).
    try std.testing.expect(counted_multiway_switches >= 1);
    try expectLirInspection(six_tag_match_app, checkRankProcShape);
}

test "a Boxy match mixing bare and qualified tags of a nominal union reads one discriminant" {
    // `Color.Green` and `Green` name the same tag of the same value, so every
    // row tests one tag position.
    try harness.expectLirInspectionWithOptions(
        \\Color := [Red, Green, Blue, Yellow, Purple, Orange]
        \\
        \\rank : Color -> I64
        \\rank = |c| match c {
        \\    Red => 1
        \\    Color.Green => 2
        \\    Blue => 3
        \\    Color.Yellow => 4
        \\    Purple => 5
        \\    Orange => 6
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    colors : List(Color)
        \\    colors = if List.len(args) > 100 { [Red] } else { [Red, Color.Green, Blue, Yellow, Purple, Orange] }
        \\    echo!(Str.inspect(List.map(colors, rank)))
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .boxy }, checkRankProcShape);
}

fn listMatchApp(comptime branch_count: usize) []const u8 {
    const built = comptime blk: {
        var body: []const u8 =
            \\f : List(U64) -> U64
            \\f = |xs| match xs {
            \\
        ;
        // Branches [1, ..] => 1, [1, 2, ..] => 2, ...—the PR 9707 family
        // shape: each branch adds one more matched element.
        for (1..branch_count + 1) |n| {
            var pat: []const u8 = "    [";
            for (1..n + 1) |i| {
                if (i > 1) pat = pat ++ ", ";
                pat = pat ++ std.fmt.comptimePrint("{d}", .{i});
            }
            pat = pat ++ std.fmt.comptimePrint(", ..] => {d}\n", .{n});
            body = body ++ pat;
        }
        body = body ++
            \\    _ => 0
            \\}
            \\
            \\main! : List(Str) => Try({}, [Exit(I8), ..])
            \\main! = |args| {
            \\    # Runtime-derived list so the match is not constant-folded.
            \\    xs = List.map(args, Str.count_utf8_bytes)
            \\    echo!(Str.inspect(f(xs)))
            \\    Ok({})
            \\}
        ;
        break :blk body;
    };
    return built;
}

test "the PR 9707 list-match family stays linear in statement count" {
    try expectLirInspection(listMatchApp(3), countShapes);
    const count3 = counted_total_stmts;
    try expectLirInspection(listMatchApp(4), countShapes);
    const count4 = counted_total_stmts;
    try expectLirInspection(listMatchApp(5), countShapes);
    const count5 = counted_total_stmts;

    // PR 9707 measured 1136 -> 4272 -> 16816 statements for this family when
    // sharing was broken (~4x per added branch). Linear growth means the two
    // deltas are close and small; the second delta being 2x the first is the
    // regression alarm.
    const delta_a = count4 - count3;
    const delta_b = count5 - count4;
    try std.testing.expect(delta_b < delta_a * 2);
    try std.testing.expect(delta_a < 200);
    try std.testing.expect(delta_b < 200);
}

test "guard, string, list, and as-pattern matches pass ARC certification" {
    try expectLowersToLir(
        \\describe : Try(I64, Str), Bool -> Str
        \\describe = |v, flag| match v {
        \\    Ok(n) if flag => Str.inspect(n * 10)
        \\    Ok(0) => "zero"
        \\    Ok(n) as whole if n > 5 => Str.inspect((n, whole))
        \\    Ok(_) => "small"
        \\    Err("exact") => "lit"
        \\    Err("pre${rest}") => rest
        \\    Err("${a}!") if flag => a
        \\    Err("${b}!") => b
        \\    Err(_) => "other"
        \\}
        \\
        \\pick : List(Try(I64, Str)) -> I64
        \\pick = |xs| match xs {
        \\    [] => 0
        \\    [Ok(a)] => a
        \\    [Ok(a), .. as rest] => a + pick(rest)
        \\    [Err(_), last] => result_or(last, -1)
        \\    [_, ..] => -2
        \\}
        \\
        \\result_or : Try(I64, Str), I64 -> I64
        \\result_or = |v, fallback| match v {
        \\    Ok(n) => n
        \\    Err(_) => fallback
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |_args| {
        \\    echo!(describe(Ok(7), True))
        \\    echo!(describe(Err("pretty"), False))
        \\    echo!(Str.inspect(pick([Ok(1), Ok(2), Err("x"), Ok(4)])))
        \\    Ok({})
        \\}
    );
}

test "nominal record match with declared order differing from backing order lowers" {
    try expectLowersToLir(
        \\P := { y : U8, x : U64 }
        \\
        \\get : P -> U64
        \\get = |p| match p {
        \\    P.({ y: 1, x }) => x
        \\    P.({ y, x: 2 }) => U8.to_u64(y) * 100
        \\    P.({ y, x }) => x + U8.to_u64(y)
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |_args| {
        \\    a : P
        \\    a = { y: 1, x: 77 }
        \\    echo!(Str.inspect(get(a)))
        \\    Ok({})
        \\}
    );
}

test "match lowering is deterministic" {
    try expectDeterministicLir(
        \\f : Try(I64, Str) -> I64
        \\f = |v| match v {
        \\    Ok(1) => 10
        \\    Ok(n) if n > 5 => n
        \\    Ok(_) => 0
        \\    Err("x") => -1
        \\    Err(_) => -2
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |_args| {
        \\    echo!(Str.inspect(f(Ok(3))))
        \\    Ok({})
        \\}
    );
}
