//! Tests for the `expected_loop_split` LIR pass: a loop that continues from
//! the uncommon arm of a `bool_likely` branch gets a second version, and a
//! loop whose uncommon arm leaves it, or that holds no such branch, is left
//! as written.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");

const harness = @import("lower_to_lir_harness.zig");

/// `total` reads `values` at caller-chosen indexes inside a loop. `List.get`
/// tests the index behind `bool_likely`, and `miss` says what the loop does
/// with an index out of bounds.
fn pickApp(comptime miss: []const u8) []const u8 {
    return "total : List(U64), List(U64) -> U64\n" ++
        "total = |values, picks| {\n" ++
        "    var $sum = 0.U64\n" ++
        "    for pick in picks {\n" ++
        "        match List.get(values, pick) {\n" ++
        "            Ok(value) => {\n" ++
        "                $sum = $sum.plus_wrap(value)\n" ++
        "            }\n" ++
        "            Err(_) => {\n" ++
        "                " ++ miss ++ "\n" ++
        "            }\n" ++
        "        }\n" ++
        "    }\n" ++
        "    $sum\n" ++
        "}\n" ++
        "\n" ++
        "main! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
        "main! = |args| {\n" ++
        "    lens = args.map(|arg| arg.count_utf8_bytes())\n" ++
        "    echo!(Str.inspect(total(lens, lens) + total(lens, [args.len()])))\n" ++
        "    Ok({})\n" ++
        "}\n";
}

/// How many times the program reads a list element, and how many statements
/// the split made.
const Shape = struct {
    found_total_proc: bool = false,
    element_reads: usize = 0,
    split_stmts: usize = 0,
};

var counted: Shape = .{};

fn countTotalShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    counted = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        const reads = std.mem.count(u8, text, "list_get_unsafe");
        if (reads == 0) continue;
        counted.found_total_proc = true;
        counted.element_reads += reads;
    }
    for (0..store.cfStmtCount()) |index| {
        const id: lir.LIR.CFStmtId = @fromBackingInt(@as(u32, @intCast(index)));
        if (store.stmtOrigin(id).kind == .expected_loop_split) counted.split_stmts += 1;
    }
}

test "a loop that continues after a List.get miss gets a second version" {
    try harness.expectLirInspectionWithOptions(
        pickApp("$sum = $sum.plus_wrap(1)"),
        .{ .inline_mode = .wrappers, .split_expected_loops = false },
        countTotalShape,
    );
    try std.testing.expect(counted.found_total_proc);
    const unsplit_reads = counted.element_reads;
    try std.testing.expectEqual(@as(usize, 0), counted.split_stmts);

    try harness.expectLirInspectionWithOptions(
        pickApp("$sum = $sum.plus_wrap(1)"),
        .{ .inline_mode = .wrappers, .split_expected_loops = true },
        countTotalShape,
    );
    try std.testing.expect(counted.found_total_proc);
    // The loop as written and the version the common case runs each read
    // the element once, so the split adds one read to the program.
    try std.testing.expectEqual(unsplit_reads + 1, counted.element_reads);
    try std.testing.expect(counted.split_stmts > 0);
}

test "a loop that a List.get miss leaves is not split" {
    try harness.expectLirInspectionWithOptions(
        pickApp("return $sum"),
        .{ .inline_mode = .wrappers, .split_expected_loops = false },
        countTotalShape,
    );
    try std.testing.expect(counted.found_total_proc);
    const unsplit_reads = counted.element_reads;

    try harness.expectLirInspectionWithOptions(
        pickApp("return $sum"),
        .{ .inline_mode = .wrappers, .split_expected_loops = true },
        countTotalShape,
    );
    try std.testing.expect(counted.found_total_proc);
    try std.testing.expectEqual(unsplit_reads, counted.element_reads);
    try std.testing.expectEqual(@as(usize, 0), counted.split_stmts);
}

test "LIR pass workers deterministically split expected loops" {
    try harness.expectLirPassParallelismDeterministicLir(
        .{ .app_body = pickApp("$sum = $sum.plus_wrap(1)") },
        .{ .inline_mode = .wrappers, .split_expected_loops = true },
        &.{.expected_loop_split},
    );
}
