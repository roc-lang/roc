//! A seamless slice cut from a borrowed parent, used only inside the parent's
//! borrow, costs no reference counting: making it does not retain the parent
//! and dropping it does not release it.
//! Repro for https://github.com/roc-lang/roc/issues/13119.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");

const harness = @import("lower_to_lir_harness.zig");

/// `text` is a borrowed parameter for the whole of `sum_rows`; each row reads
/// one value `row` computes from it, which never escapes the loop.
fn rowsApp(comptime row: []const u8) []const u8 {
    return "sum_rows : Str, U64 -> U64\n" ++
        "sum_rows = |text, rows| {\n" ++
        "    total = text.count_utf8_bytes()\n" ++
        "    var $sum = 0.U64\n" ++
        "    for i in (0.U64).until(rows) {\n" ++
        "        start = i % (total + 1)\n" ++
        "        $sum = $sum + " ++ row ++ "\n" ++
        "    }\n" ++
        "    $sum\n" ++
        "}\n" ++
        "\n" ++
        "main! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
        "main! = |args| {\n" ++
        "    text = args.get(0) ?? \"\"\n" ++
        "    echo!(sum_rows(text, args.len()).to_str())\n" ++
        "    Ok({})\n" ++
        "}\n";
}

const Shape = struct {
    found: bool = false,
    increfs: usize = 0,
    decrefs: usize = 0,
};

var counted: Shape = .{};

/// Counts the reference counting in the procedure that runs the loop, which
/// is the only one that computes `i % (total + 1)`.
fn countLoopShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    counted = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "low_level num_rem_by_checked(") == 0) continue;
        try std.testing.expect(!counted.found);
        counted = .{
            .found = true,
            .increfs = std.mem.count(u8, text, "incref "),
            .decrefs = std.mem.count(u8, text, "decref "),
        };
    }
}

test "issue 13119: a slice of a borrowed Str that stays in the loop is neither retained nor released" {
    const opts: harness.LirLoweringOptions = .{ .inline_mode = .wrappers };

    // The baseline row reads the whole text and cuts no slice.
    try harness.expectLirInspectionWithOptions(rowsApp("text.count_utf8_bytes() - start"), opts, countLoopShape);
    try std.testing.expect(counted.found);
    const whole = counted;

    // Cutting a slice of `text` per row and reading its length adds no
    // retain of `text` at the cut and no release at the slice's drop.
    try harness.expectLirInspectionWithOptions(rowsApp("(text.drop_first_bytes(start) ?? \"\").count_utf8_bytes()"), opts, countLoopShape);
    try std.testing.expect(counted.found);
    try std.testing.expectEqual(whole.increfs, counted.increfs);
    try std.testing.expectEqual(whole.decrefs, counted.decrefs);
}
