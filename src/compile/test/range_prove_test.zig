//! Tests for the range-prove LIR pass: checks that a dominating margin guard
//! proves away are rewritten to proven forms, and checks the prover cannot
//! justify stay fully checked.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");

const harness = @import("lower_to_lir_harness.zig");

/// A miniature decode fastloop: a while loop whose margin guard dominates an
/// eight-byte read and cursor arithmetic, mirroring the shape the pass exists
/// to prove. The 16-byte margin makes the read's bounds test, the `?? 0`
/// fallback, and the advance's underflow check all provably dead.
fn fastloopApp(comptime margin: []const u8) []const u8 {
    return fastloopAppWithResult(margin, "n");
}

fn fastloopAppWithResult(comptime margin: []const u8, comptime result: []const u8) []const u8 {
    return "decode : List(U8), U64 -> U64\n" ++
        "decode = |input, start| {\n" ++
        "    in_len = List.len(input)\n" ++
        "    var $in_next = start\n" ++
        "    var $acc = 0.U64\n" ++
        "    while $in_next + " ++ margin ++ " <= in_len {\n" ++
        "        word = U64.from_le_bytes(input, $in_next) ?? 0\n" ++
        "        $acc = $acc.bitwise_or(word)\n" ++
        "        $in_next = $in_next + 7 - $acc.shr_zf_wrap(3).bitwise_and(7)\n" ++
        "    }\n" ++
        "    $acc\n" ++
        "}\n" ++
        "\n" ++
        "main! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
        "main! = |args| {\n" ++
        "    n = decode(Str.to_utf8(Str.join_with(args, \",\")), 0)\n" ++
        "    echo!(Str.inspect(" ++ result ++ "))\n" ++
        "    Ok({})\n" ++
        "}\n";
}

const Shape = struct {
    found_decode_proc: bool = false,
    plus_checked: usize = 0,
    minus_checked: usize = 0,
    is_lt: usize = 0,
    is_gt: usize = 0,
    is_gte: usize = 0,
    sub_overflows: usize = 0,
    switches: usize = 0,
};

var counted: Shape = .{};

fn countDecodeShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    counted = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "num_from_le_bytes_unchecked") == 0) continue;
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) {
            std.debug.print("\n===== decode proc =====\n{s}\n", .{text});
        }
        counted = .{
            .found_decode_proc = true,
            .plus_checked = std.mem.count(u8, text, "num_int_add_crash_on_overflow"),
            .minus_checked = std.mem.count(u8, text, "num_int_sub_crash_on_overflow"),
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .is_gt = std.mem.count(u8, text, "num_is_gt("),
            .is_gte = std.mem.count(u8, text, "num_is_gte("),
            .sub_overflows = std.mem.count(u8, text, "num_int_sub_overflows("),
            .switches = std.mem.count(u8, text, "switch "),
        };
        return;
    }
}

test "LIR pass workers deterministically prove runtime range guards" {
    // Keep checked arithmetic in main! as well as decode, and call decode
    // twice so it stays a procedure of its own, so release builds admit two
    // procedures instead of running a single range task serially.
    try harness.expectLirPassParallelismDeterministicLir(
        .{ .app_body = fastloopAppWithResult("16", "n + decode(Str.to_utf8(Str.join_with(args, \";\")), args.len())") },
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        &.{.range},
    );
}

test "a 16-byte margin guard proves away the read's bounds test and the advance's checks" {
    try harness.expectLirInspectionWithOptions(
        fastloopApp("16"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countDecodeShape,
    );
    try std.testing.expect(counted.found_decode_proc);
    // The margin test itself keeps its overflow check: the loop entry cursor
    // is caller-controlled, so `start + 16` may genuinely overflow.
    try std.testing.expectEqual(@as(usize, 1), counted.plus_checked);
    // The advance's `+ 7` was proven (cursor is at most len - 16) and its
    // subtraction was proven (the subtrahend is masked to at most 7).
    try std.testing.expectEqual(@as(usize, 0), counted.minus_checked);
    // Both halves of the read's bounds test folded to constants.
    try std.testing.expectEqual(@as(usize, 0), counted.is_lt);
    try std.testing.expectEqual(@as(usize, 0), counted.is_gt);
    // Only the loop's own margin switch survives; the bounds-test switch and
    // the `?? 0` fallback switch folded to their safe arms.
    try std.testing.expectEqual(@as(usize, 1), counted.switches);
}

test "a margin too small for the read keeps every bounds check" {
    try harness.expectLirInspectionWithOptions(
        fastloopApp("4"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countDecodeShape,
    );
    try std.testing.expect(counted.found_decode_proc);
    // A four-byte margin cannot justify an eight-byte read: the wrapper's
    // bound test survives. Its saturating limit `len - 8` subtracts a
    // literal from a length no pass changes, so the loop's entry tests once
    // whether the list holds eight bytes, and the copy that test guards
    // computes the limit unchecked. The loop as written keeps the limit's
    // overflow test, and both versions keep the bound test and its
    // switches: three in the loop as written, two in the copy, and the
    // entry test's own.
    try std.testing.expectEqual(@as(usize, 1), counted.sub_overflows);
    try std.testing.expectEqual(@as(usize, 2), counted.is_gte);
    try std.testing.expectEqual(@as(usize, 6), counted.switches);
    // The margin add still cannot be proven overflow-free in either
    // version: the entry cursor is caller-controlled. The advance's `+ 7`
    // is provable even here: the margin fact survives the fallback merge
    // (both edges carry it), and a cursor bounded by a list length cannot
    // exceed a signed 64-bit count, so adding seven cannot wrap. The
    // advance's subtraction is provable too: control past the surviving
    // checked add means its result is exact and at least seven, which
    // covers the masked subtrahend.
    try std.testing.expectEqual(@as(usize, 2), counted.plus_checked);
    try std.testing.expectEqual(@as(usize, 0), counted.minus_checked);
}

test "the pass leaves the shape untouched when disabled" {
    try harness.expectLirInspectionWithOptions(
        fastloopApp("16"),
        .{ .inline_mode = .wrappers },
        countDecodeShape,
    );
    try std.testing.expect(counted.found_decode_proc);
    try std.testing.expectEqual(@as(usize, 2), counted.plus_checked);
    try std.testing.expectEqual(@as(usize, 1), counted.minus_checked);
    try std.testing.expectEqual(@as(usize, 1), counted.sub_overflows);
    try std.testing.expectEqual(@as(usize, 1), counted.is_gte);
    try std.testing.expectEqual(@as(usize, 3), counted.switches);
}

const ArithmeticShape = struct {
    found: bool = false,
    add_wrap: usize = 0,
    add_crash: usize = 0,
    add_overflows: usize = 0,
    add_proven: usize = 0,
    sub_crash: usize = 0,
    sub_proven: usize = 0,
    mul_crash: usize = 0,
    mul_proven: usize = 0,
    switches: usize = 0,
    crashes: usize = 0,
    literal_three: usize = 0,
};

const ArithmeticSelection = enum {
    masked_mul,
    two_masked_add,
    overflow_predicate,
    folded_try,
    same_sign_chain,
    mixed_sign_chain,
    overflow_crash,
};

var arithmetic_shape: ArithmeticShape = .{};
var arithmetic_selection: ArithmeticSelection = .masked_mul;

fn countArithmeticShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    arithmetic_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 20);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.c.getenv("RANGE_PROVE_DUMP_ALL") != null) std.debug.print("\n===== arithmetic candidate =====\n{s}\n", .{text});
        const selected = switch (arithmetic_selection) {
            .masked_mul => std.mem.count(u8, text, "num_int_mul_") > 0 and std.mem.count(u8, text, "num_bitwise_and") == 1,
            .two_masked_add => std.mem.count(u8, text, "num_int_add_") > 0 and std.mem.count(u8, text, "num_bitwise_and") == 2,
            .overflow_predicate => std.mem.count(u8, text, "num_int_add_overflows") > 0,
            .folded_try => std.mem.count(u8, text, "num_bitwise_and") == 1 and std.mem.count(u8, text, "num_int_add_proven_cannot_overflow") > 0,
            .same_sign_chain => std.mem.count(u8, text, "num_int_add_wrap") > 0 and std.mem.count(u8, text, "literal 3") > 0,
            .mixed_sign_chain => std.mem.count(u8, text, "num_int_add_crash_on_overflow") > 0 and std.mem.count(u8, text, "num_int_sub_") > 0,
            .overflow_crash => std.mem.count(u8, text, "num_bitwise_and") > 0 and std.mem.count(u8, text, "crash") > 0,
        };
        if (!selected) continue;
        arithmetic_shape = .{
            .found = true,
            .add_wrap = std.mem.count(u8, text, "num_int_add_wrap"),
            .add_crash = std.mem.count(u8, text, "num_int_add_crash_on_overflow"),
            .add_overflows = std.mem.count(u8, text, "num_int_add_overflows"),
            .add_proven = std.mem.count(u8, text, "num_int_add_proven_cannot_overflow"),
            .sub_crash = std.mem.count(u8, text, "num_int_sub_crash_on_overflow"),
            .sub_proven = std.mem.count(u8, text, "num_int_sub_proven_cannot_overflow"),
            .mul_crash = std.mem.count(u8, text, "num_int_mul_crash_on_overflow"),
            .mul_proven = std.mem.count(u8, text, "num_int_mul_proven_cannot_overflow"),
            .switches = std.mem.count(u8, text, "switch "),
            .crashes = std.mem.count(u8, text, "crash"),
            .literal_three = std.mem.count(u8, text, "literal 3"),
        };
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== arithmetic proc =====\n{s}\n", .{text});
        return;
    }
}

fn arithmeticApp(comptime body: []const u8, comptime call: []const u8) []const u8 {
    return body ++
        "\nmain! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
        "main! = |_args| {\n" ++
        "    echo!(Str.inspect(" ++ call ++ "))\n" ++
        "    Ok({})\n" ++
        "}\n";
}

const MeetShape = struct {
    found: bool = false,
    is_lt: usize = 0,
    get_unsafe: usize = 0,
    mul_crash: usize = 0,
    mul_proven: usize = 0,
};

const MeetSelection = enum {
    hashed_read,
    scaled_byte,
};

var meet_shape: MeetShape = .{};
var meet_selection: MeetSelection = .hashed_read;

fn countMeetShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    meet_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 20);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "list_get_unsafe") == 0) continue;
        const selected = switch (meet_selection) {
            .hashed_read => std.mem.count(u8, text, "num_shift_right_zf_by") > 0,
            .scaled_byte => std.mem.count(u8, text, "num_int_mul_") > 0,
        };
        if (!selected) continue;
        meet_shape = .{
            .found = true,
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .get_unsafe = std.mem.count(u8, text, "list_get_unsafe"),
            .mul_crash = std.mem.count(u8, text, "num_int_mul_crash_on_overflow"),
            .mul_proven = std.mem.count(u8, text, "num_int_mul_proven_cannot_overflow"),
        };
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== meet proc =====\n{s}\n", .{text});
        return;
    }
}

const ColdShape = struct {
    found: bool = false,
    cold_defaults: usize = 0,
};

var cold_shape: ColdShape = .{};

fn countColdDefaults(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    cold_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 20);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "list_get_unsafe") == 0) continue;
        cold_shape = .{ .found = true, .cold_defaults = std.mem.count(u8, text, "default_cold=true") };
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== cold proc =====\n{s}\n", .{text});
        return;
    }
}

const FillShape = struct {
    found: bool = false,
    unsafe_appends: usize = 0,
    reserves: usize = 0,
    fits_checks: usize = 0,
};

var fill_shape: FillShape = .{};

fn countFillShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    fill_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 20);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "list_with_capacity") == 0) continue;
        fill_shape = .{
            .found = true,
            .unsafe_appends = std.mem.count(u8, text, "list_append_unsafe"),
            .reserves = std.mem.count(u8, text, "list_reserve_for_append("),
            .fits_checks = std.mem.count(u8, text, "num_is_gte("),
        };
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== fill proc =====\n{s}\n", .{text});
        return;
    }
}

test "a counted fill of a reserved list runs its appends unchecked once the slack is seen to cover the loop" {
    try harness.expectLirInspectionWithOptions(
        arithmeticApp(
            "fill : U64, U8 -> U64\n" ++
                "fill = |n, x| {\n" ++
                "    var $out = List.with_capacity(n)\n" ++
                "    var $i = 0\n" ++
                "    while $i < n {\n" ++
                "        $out = List.append($out, x)\n" ++
                "        $i = $i + 1\n" ++
                "    }\n" ++
                "    List.len($out)\n" ++
                "}\n" ++
                "# A second caller keeps `List.append` a procedure the loop calls,\n" ++
                "# rather than a body inlined at its one use.\n" ++
                "tail : List(U8), U8 -> U64\n" ++
                "tail = |xs, x| List.len(List.append(xs, x))\n",
            "fill(List.len(_args), 3) + tail(Str.to_utf8(Str.join_with(_args, \",\")), 4)",
        ),
        .{ .inline_mode = .wrappers },
        countFillShape,
    );
    try std.testing.expect(fill_shape.found);
    // The checked body keeps its reserve behind the limit diamond; the
    // versioned copy appends without one; the head compares the spare
    // against the remaining iterations.
    try std.testing.expectEqual(@as(usize, 2), fill_shape.unsafe_appends);
    try std.testing.expectEqual(@as(usize, 1), fill_shape.reserves);
    try std.testing.expect(fill_shape.fits_checks >= 1);
}

test "a checked list read's miss arm lowers as the cold default of its bounds switch" {
    try harness.expectLirInspectionWithOptions(
        arithmeticApp(
            "pick : List(U8), U64 -> U64\npick = |xs, i| (List.get(xs, i) ?? 0).to_u64()\n",
            "pick(Str.to_utf8(Str.join_with(_args, \",\")), List.len(_args))",
        ),
        .{ .inline_mode = .wrappers, .prove_ranges = false },
        countColdDefaults,
    );
    try std.testing.expect(cold_shape.found);
    try std.testing.expect(cold_shape.cold_defaults >= 1);
}

test "a hash bounded by a guard on entry and a shift on the back edge proves its table read" {
    meet_selection = .hashed_read;
    // The loop parameter meets two different derivations of the same
    // constant bound: the entry guard and the shift's range, whose amount
    // is a narrowing of a literal difference.
    try harness.expectLirInspectionWithOptions(
        arithmeticApp(
            "walk : List(U16), U64, List(U8), U64 -> U64\n" ++
                "walk = |tab, h0, input, n| {\n" ++
                "    if List.len(tab) < 256 or h0 >= 256 {\n" ++
                "        return 0\n" ++
                "    } else {\n" ++
                "    }\n" ++
                "    var $h = h0\n" ++
                "    var $i = 0\n" ++
                "    var $acc = 0.U64\n" ++
                "    while $i < n {\n" ++
                "        $acc = $acc.plus_wrap((List.get(tab, $h) ?? 0).to_u64())\n" ++
                "        seq = U32.from_le_bytes(input, $i) ?? 0\n" ++
                "        $h = seq.times_wrap(0x1E35A7BD).shr_zf_wrap((32.U64 - 8).to_u8_wrap()).to_u64()\n" ++
                "        $i = $i + 1\n" ++
                "    }\n" ++
                "    $acc\n" ++
                "}\n",
            "walk([], 0, Str.to_utf8(Str.join_with(_args, \",\")), List.len(_args))",
        ),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMeetShape,
    );
    try std.testing.expect(meet_shape.found);
    // The word read's saturating limit `len - 4` subtracts a literal from a
    // length no pass changes, so the loop's entry tests once whether the
    // input holds four bytes and the copy that test guards computes the
    // limit unchecked. The table read is unchecked in the loop as written
    // and in the copy.
    try std.testing.expectEqual(@as(usize, 2), meet_shape.get_unsafe);
    // The entry guard's length test remains, as do the loop condition of
    // each version and the word read's bound test against its saturating
    // limit, which is not a `<`; the table read's bounds test is proven
    // away in both.
    try std.testing.expectEqual(@as(usize, 3), meet_shape.is_lt);
}

test "a byte merged from a read and a literal keeps its byte range for the overflow proof" {
    meet_selection = .scaled_byte;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp(
            "cost : List(U8), U64, U64 -> U64\ncost = |bits, slot, base| base + (List.get(bits, slot) ?? 0).to_u64() * 16\n",
            "cost(Str.to_utf8(Str.join_with(_args, \",\")), List.len(_args), 3)",
        ),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMeetShape,
    );
    try std.testing.expect(meet_shape.found);
    try std.testing.expectEqual(@as(usize, 0), meet_shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 1), meet_shape.mul_proven);
}

const SearchShape = struct {
    found: bool = false,
    is_lt: usize = 0,
    get_unsafe: usize = 0,
    folded: usize = 0,
};

var search_shape: SearchShape = .{};

fn countSearchShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    search_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 20);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "list_get_unsafe") == 0 or std.mem.count(u8, text, "i16_to_u64_wrap") == 0) continue;
        search_shape = .{
            .found = true,
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .get_unsafe = std.mem.count(u8, text, "list_get_unsafe"),
            .folded = std.mem.count(u8, text, "tag v1 d1"),
        };
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== search proc =====\n{s}\n", .{text});
        return;
    }
}

const real_search =
    "Match : { length : U64, offset : U64 }\n" ++
    "ext : List(U8), U64, U64, U64, U64 -> U64\n" ++
    "ext = |input, a, b, start_len, max_len| {\n" ++
    "    var $len = start_len\n" ++
    "    while $len < max_len and (List.get(input, a.plus_wrap($len)) ?? 0) == (List.get(input, b.plus_wrap($len)) ?? 1) {\n" ++
    "        $len = $len + 1\n" ++
    "    }\n" ++
    "    $len\n" ++
    "}\n" ++
    "mi : U64, I16 -> U64\n" ++
    "mi = |in_base, node| in_base.to_i64_wrap().plus_wrap(node.to_i64()).to_u64_wrap()\n" ++
    "longest_match : List(I16), I16, I16, U64, List(U8), U64, U64, U64, U64, U64 -> Try(Match, [CompressBug])\n" ++
    "longest_match = |next_tab, cur_node3, cur_node4, in_base, input, in_next, best_len_in, max_len, nice_len, max_search_depth| {\n" ++
    "    if List.len(input) < 4 {\n" ++
    "        return Err(CompressBug)\n" ++
    "    } else {\n" ++
    "    }\n" ++
    "    # The chain table is one window long, so every masked chain index is in\n" ++
    "    # range. Establishing that once here lets the bounds test on each chain\n" ++
    "    # read fold away instead of running per candidate. The node is masked\n" ++
    "    # before it is widened so the next read's address needs only the mask\n" ++
    "    # on top of the load, which is the loop's critical path.\n" ++
    "    if List.len(next_tab) < 32768 {\n" ++
    "        return Err(CompressBug)\n" ++
    "    } else {\n" ++
    "    }\n" ++
    "    cur_pos = in_next - in_base\n" ++
    "    cutoff = cur_pos.to_i32_wrap() - 32768\n" ++
    "\n" ++
    "    var $best_len = best_len_in\n" ++
    "    var $best_match_at = in_next\n" ++
    "\n" ++
    "    seq4 = U32.from_le_bytes(input, in_next) ?? 0\n" ++
    "    var $node4 = cur_node4\n" ++
    "    var $depth = max_search_depth\n" ++
    "    var $done = 0.U64\n" ++
    "\n" ++
    "    if $best_len < 4 {\n" ++
    "        if cur_node3.to_i32() <= cutoff {\n" ++
    "            $done = 1\n" ++
    "        } else {\n" ++
    "            if $best_len < 3 {\n" ++
    "                match_at = mi(in_base, cur_node3)\n" ++
    "                if (U32.from_le_bytes(input, match_at) ?? 0).bitwise_and(0xFFFFFF)\n" ++
    "                    == seq4.bitwise_and(0xFFFFFF) {\n" ++
    "                    $best_len = 3\n" ++
    "                    $best_match_at = match_at\n" ++
    "                } else {\n" ++
    "                }\n" ++
    "            } else {\n" ++
    "            }\n" ++
    "\n" ++
    "            if $node4.to_i32() <= cutoff {\n" ++
    "                $done = 1\n" ++
    "            } else {\n" ++
    "                # Walk the chain until four bytes agree.\n" ++
    "                var $found_at = 0.U64\n" ++
    "                while True {\n" ++
    "                    match_at = mi(in_base, $node4)\n" ++
    "                    if (U32.from_le_bytes(input, match_at) ?? 0) == seq4 {\n" ++
    "                        $found_at = match_at\n" ++
    "                        break\n" ++
    "                    } else {\n" ++
    "                    }\n" ++
    "                    $node4 = List.get(next_tab, $node4.bitwise_and(32767).to_u64_wrap()) ?? 0\n" ++
    "                    $depth = $depth.minus_wrap(1)\n" ++
    "                    if $node4.to_i32() <= cutoff or $depth == 0 {\n" ++
    "                        $done = 1\n" ++
    "                        break\n" ++
    "                    } else {\n" ++
    "                    }\n" ++
    "                }\n" ++
    "\n" ++
    "                if $done == 0 {\n" ++
    "                    $best_match_at = $found_at\n" ++
    "                    $best_len = ext(input, in_next, $found_at, 4, max_len)\n" ++
    "                    if $best_len >= nice_len {\n" ++
    "                        $done = 1\n" ++
    "                    } else {\n" ++
    "                        $node4 = List.get(next_tab, $node4.bitwise_and(32767).to_u64_wrap()) ?? 0\n" ++
    "                        $depth = $depth.minus_wrap(1)\n" ++
    "                        if $node4.to_i32() <= cutoff or $depth == 0 {\n" ++
    "                            $done = 1\n" ++
    "                        } else {\n" ++
    "                        }\n" ++
    "                    }\n" ++
    "                } else {\n" ++
    "                }\n" ++
    "            }\n" ++
    "        }\n" ++
    "    } else {\n" ++
    "        if $node4.to_i32() <= cutoff or $best_len >= nice_len {\n" ++
    "            $done = 1\n" ++
    "        } else {\n" ++
    "        }\n" ++
    "    }\n" ++
    "\n" ++
    "    # Now look only for matches longer than the one in hand.\n" ++
    "    while $done == 0 {\n" ++
    "        var $cand_at = 0.U64\n" ++
    "        while True {\n" ++
    "            match_at = mi(in_base, $node4)\n" ++
    "            # The four bytes ending just past the current best length\n" ++
    "            # are what a longer match must agree on, so check them\n" ++
    "            # before anything else.\n" ++
    "            # Wrapping arithmetic: positions are far below 2^63, and a checked\n" ++
    "            # add or subtract would put an overflow branch on every candidate.\n" ++
    "            if (U32.from_le_bytes(input, match_at.plus_wrap($best_len).minus_wrap(3)) ?? 0)\n" ++
    "                == (U32.from_le_bytes(input, in_next.plus_wrap($best_len).minus_wrap(3)) ?? 0)\n" ++
    "                and (U32.from_le_bytes(input, match_at) ?? 0)\n" ++
    "                    == (U32.from_le_bytes(input, in_next) ?? 0) {\n" ++
    "                $cand_at = match_at\n" ++
    "                break\n" ++
    "            } else {\n" ++
    "            }\n" ++
    "            $node4 = List.get(next_tab, $node4.bitwise_and(32767).to_u64_wrap()) ?? 0\n" ++
    "            $depth = $depth.minus_wrap(1)\n" ++
    "            if $node4.to_i32() <= cutoff or $depth == 0 {\n" ++
    "                $done = 1\n" ++
    "                break\n" ++
    "            } else {\n" ++
    "            }\n" ++
    "        }\n" ++
    "\n" ++
    "        if $done == 0 {\n" ++
    "            len = ext(input, in_next, $cand_at, 4, max_len)\n" ++
    "            if len > $best_len {\n" ++
    "                $best_len = len\n" ++
    "                $best_match_at = $cand_at\n" ++
    "                if $best_len >= nice_len {\n" ++
    "                    $done = 1\n" ++
    "                } else {\n" ++
    "                }\n" ++
    "            } else {\n" ++
    "            }\n" ++
    "            if $done == 0 {\n" ++
    "                $node4 = List.get(next_tab, $node4.bitwise_and(32767).to_u64_wrap()) ?? 0\n" ++
    "                $depth = $depth.minus_wrap(1)\n" ++
    "                if $node4.to_i32() <= cutoff or $depth == 0 {\n" ++
    "                    $done = 1\n" ++
    "                } else {\n" ++
    "                }\n" ++
    "            } else {\n" ++
    "            }\n" ++
    "        } else {\n" ++
    "        }\n" ++
    "    }\n" ++
    "\n" ++
    "    Ok({ length: $best_len, offset: in_next - $best_match_at })\n" ++
    "}\n" ++
    "\n" ++
    "## Insert `count` positions into the tables without searching them.\n" ++
    "\n" ++
    "main! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
    "main! = |_args| {\n" ++
    "    r = longest_match([], 1, 2, 0, Str.to_utf8(Str.join_with(_args, \",\")), 9, 3, 20, 16, 8) ?? { length: 0, offset: 0 }\n" ++
    "    echo!(Str.inspect(r.length))\n" ++
    "    Ok({})\n" ++
    "}\n";

// The hash-chain search of a lazy compressor: a first walk for a four-byte
// match, then a restart loop that walks the chain for longer matches. The
// loops lower to joins that jump among one another, so the chain table's
// length guard reaches the later walks only through several persisted meets
// across walk regions.
test "the lazy matchfinder's search proves every chain read against its entry guard" {
    try harness.expectLirInspectionWithOptions(
        real_search,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countSearchShape,
    );
    try std.testing.expect(search_shape.found);
    // The chain walk makes a four-byte read whose bounds test nothing
    // before the loop decides. A test of the current position against the
    // input's length where the walk is entered decides it, which guards a
    // copy of the walk. The chain read the walk makes on every pass
    // appears in both versions; the read made once the walk has exited is
    // shared.
    try std.testing.expectEqual(@as(usize, 5), search_shape.get_unsafe);
    // Only the two entry guards and the two loop conditions compare with
    // `<`; every chain read's bounds test is proven away.
    try std.testing.expectEqual(@as(usize, 4), search_shape.is_lt);
}

const real_skip =
    "State : { hash_tab : List(I16), in_cur_base : U64, next_hash : U64 }\n" ++
    "required_nbytes : U64\n" ++
    "required_nbytes = 5\n" ++
    "table_size : U64\n" ++
    "table_size = 65536\n" ++
    "hash_order : U64\n" ++
    "hash_order = 15\n" ++
    "lz_hash : U32, U64 -> U64\n" ++
    "lz_hash = |seq, num_bits|\n" ++
    "    seq.times_wrap(0x1E35A7BD).shr_zf_wrap((32 - num_bits).to_u8_wrap()).to_u64()\n" ++
    "rebase : List(I16) -> Try(List(I16), [CompressBug])\n" ++
    "rebase = |table0| {\n" ++
    "    var $table = table0\n" ++
    "    n = List.len($table)\n" ++
    "    var $i = 0.U64\n" ++
    "    while $i < n {\n" ++
    "        v = List.get($table, $i) ?? 0\n" ++
    "        slid = (-32768.I16).bitwise_or(v.bitwise_and(v.shr_wrap(15).bitwise_not()))\n" ++
    "        $table = match List.set($table, $i, slid) {\n" ++
    "            Ok(next) => next\n" ++
    "            Err(_) => return Err(CompressBug)\n" ++
    "        }\n" ++
    "        $i = $i + 1\n" ++
    "    }\n" ++
    "    Ok($table)\n" ++
    "}\n" ++
    "skip_bytes : List(I16), U64, U64, List(U8), U64, U64, U64 -> Try(State, [CompressBug])\n" ++
    "skip_bytes = |tab_0, base_0, hash_0, input, in_next0, in_end, count| {\n" ++
    "    # The run ends at `end`, and every hash read the loop makes lies within\n" ++
    "    # `required_nbytes` of it. Bounding the run against the input's length\n" ++
    "    # here, and the bucket table's size once after any slide, lets the\n" ++
    "    # range prover discharge the bounds test on every read and bucket\n" ++
    "    # access in the loop, so each byte pays only for the work itself.\n" ++
    "    end = in_next0 + count\n" ++
    "    if end + required_nbytes > in_end {\n" ++
    "        Ok({ hash_tab: tab_0, in_cur_base: base_0, next_hash: hash_0 })\n" ++
    "    } else if in_end > List.len(input) {\n" ++
    "        Err(CompressBug)\n" ++
    "    } else {\n" ++
    "        var $tab = tab_0\n" ++
    "        var $base = base_0\n" ++
    "        var $in_next = in_next0\n" ++
    "        var $cur_pos = ($in_next - base_0).to_i64_wrap()\n" ++
    "        # One slide covers the whole run, since it is bounded by a window.\n" ++
    "        if $cur_pos + count.to_i64_wrap() - 1 >= 32768.to_i64_wrap() {\n" ++
    "            $tab = rebase($tab)?\n" ++
    "            $base = $base + 32768\n" ++
    "            $cur_pos = $cur_pos - 32768.to_i64_wrap()\n" ++
    "        } else {\n" ++
    "        }\n" ++
    "        if List.len($tab) < table_size {\n" ++
    "            return Err(CompressBug)\n" ++
    "        } else {\n" ++
    "        }\n" ++
    "\n" ++
    "        var $hash = hash_0\n" ++
    "        while $in_next < end {\n" ++
    "            slot0 = $hash.bitwise_and(0x7FFF) * 2\n" ++
    "            first = List.get($tab, slot0) ?? 0\n" ++
    "            tab1 = match List.set($tab, slot0 + 1, first) {\n" ++
    "                Ok(next) => next\n" ++
    "                Err(_) => return Err(CompressBug)\n" ++
    "            }\n" ++
    "            $tab = match List.set(tab1, slot0, $cur_pos.to_i16_wrap()) {\n" ++
    "                Ok(next) => next\n" ++
    "                Err(_) => return Err(CompressBug)\n" ++
    "            }\n" ++
    "\n" ++
    "            $in_next = $in_next + 1\n" ++
    "            $hash = lz_hash(U32.from_le_bytes(input, $in_next) ?? 0, hash_order)\n" ++
    "            $cur_pos = $cur_pos.plus_wrap(1)\n" ++
    "        }\n" ++
    "        Ok({ hash_tab: $tab, in_cur_base: $base, next_hash: $hash })\n" ++
    "    }\n" ++
    "}\n" ++
    "\n" ++
    "main! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
    "main! = |_args| {\n" ++
    "    r = skip_bytes([], 0, 3, Str.to_utf8(Str.join_with(_args, \",\")), 1, 90, 8) ?? { hash_tab: [], in_cur_base: 0, next_hash: 0 }\n" ++
    "    echo!(Str.inspect(r.next_hash))\n" ++
    "    Ok({})\n" ++
    "}\n";

const SkipShape = struct { found: bool = false, is_gt: usize = 0, is_lt: usize = 0, folded: usize = 0 };
var skip_shape: SkipShape = .{};

fn countSkipShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    skip_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 20);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "num_from_le_bytes_unchecked") == 0 or std.mem.count(u8, text, "list_set") == 0) continue;
        skip_shape = .{
            .found = true,
            .is_gt = std.mem.count(u8, text, "num_is_gt("),
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .folded = std.mem.count(u8, text, "tag v1 d1"),
        };
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== skip proc =====\n{s}\n", .{text});
        return;
    }
}

// The bucket matchfinder's insert run: a cursor loop whose entry guards bound
// the run against the input and the bucket table against its size. Its
// hash read and three bucket accesses per byte all prove from those guards.
test "the bucket insert run proves every table access and hash read against its entry guards" {
    try harness.expectLirInspectionWithOptions(
        real_skip,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countSkipShape,
    );
    try std.testing.expect(skip_shape.found);
    // The two entry guards are the only `>` compares left; the loop
    // conditions (the run's and the slide's) are the only `<` compares.
    try std.testing.expectEqual(@as(usize, 2), skip_shape.is_gt);
    try std.testing.expectEqual(@as(usize, 3), skip_shape.is_lt);
}

test "checked multiply is discharged from a masked range" {
    arithmetic_selection = .masked_mul;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp("calc : U8 -> U8\ncalc = |a| a.bitwise_and(15) * 4\n", "calc(List.len(_args).to_u8_wrap())"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countArithmeticShape,
    );
    try std.testing.expect(arithmetic_shape.found);
    try std.testing.expectEqual(@as(usize, 0), arithmetic_shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.mul_proven);
}

test "two bounded variables discharge checked add" {
    arithmetic_selection = .two_masked_add;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp(
            "calc : U8, U8 -> U8\ncalc = |a, b| a.bitwise_and(15) + b.bitwise_and(31)\n",
            "calc(List.len(_args).to_u8_wrap(), List.len(_args).to_u8_wrap())",
        ),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countArithmeticShape,
    );
    try std.testing.expect(arithmetic_shape.found);
    try std.testing.expectEqual(@as(usize, 0), arithmetic_shape.add_crash);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.add_proven);
}

test "a false overflow-predicate edge proves the matching wrap exact" {
    arithmetic_selection = .overflow_predicate;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp(
            "calc : U8, U8 -> U8\ncalc = |a, b| match a.plus_try(b) { Ok(value) => value, Err(Overflow) => 0 }\n",
            "calc(List.len(_args).to_u8_wrap(), List.len(_args).to_u8_wrap())",
        ),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countArithmeticShape,
    );
    try std.testing.expect(arithmetic_shape.found);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.add_overflows);
    try std.testing.expectEqual(@as(usize, 0), arithmetic_shape.add_wrap);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.add_proven);
}

test "a provably false overflow predicate folds its branch" {
    arithmetic_selection = .folded_try;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp(
            "calc : U8 -> U8\ncalc = |a| {\n    value = a.bitwise_and(15)\n    if value.plus_overflows(1) { 0 } else { value.plus_wrap(1) }\n}\n",
            "calc(List.len(_args).to_u8_wrap())",
        ),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countArithmeticShape,
    );
    try std.testing.expect(arithmetic_shape.found);
    try std.testing.expectEqual(@as(usize, 0), arithmetic_shape.add_overflows);
    try std.testing.expectEqual(@as(usize, 0), arithmetic_shape.switches);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.add_proven);
}

test "same-sign checked constants combine but mixed-sign constants do not" {
    arithmetic_selection = .same_sign_chain;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp("calc : U8 -> U8\ncalc = |a| (a + 1) + 2\n", "calc(List.len(_args).to_u8_wrap())"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countArithmeticShape,
    );
    try std.testing.expect(arithmetic_shape.found);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.add_crash);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.literal_three);

    arithmetic_selection = .mixed_sign_chain;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp("calc : U8 -> U8\ncalc = |a| (a + 100) - 100\n", "calc(List.len(_args).to_u8_wrap())"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countArithmeticShape,
    );
    try std.testing.expect(arithmetic_shape.found);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.add_crash);
    try std.testing.expectEqual(@as(usize, 0), arithmetic_shape.add_wrap);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.sub_proven);
}

test "a constant overflowing plain add becomes an unconditional crash" {
    arithmetic_selection = .overflow_crash;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp("calc : U8 -> U8\ncalc = |a| (a.bitwise_and(0) + 255) + 1\n", "calc(List.len(_args).to_u8_wrap())"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countArithmeticShape,
    );
    try std.testing.expect(arithmetic_shape.found);
    try std.testing.expectEqual(@as(usize, 0), arithmetic_shape.add_crash);
    try std.testing.expectEqual(@as(usize, 1), arithmetic_shape.crashes);
}

// Mirrors the real decode loop's structure: a conjunction in the loop
// condition, a statement-if that conditionally advances the cursor, and a
// refill after the merge whose proof needs the met cursor window.
const merge_fastloop_app =
    \\decode : List(U8), U64 -> U64
    \\decode = |input, start| {
    \\    in_len = List.len(input)
    \\    var $in_next = start
    \\    var $acc = 0.U64
    \\    var $done = 0.U64
    \\    while $done == 0 and $in_next + 24 <= in_len {
    \\        e0 = U64.from_le_bytes(input, $in_next) ?? 0
    \\        if e0.bitwise_and(1) != 0 {
    \\            $acc = $acc.bitwise_or(e0)
    \\            $in_next = $in_next + 7 - e0.shr_zf_wrap(3).bitwise_and(7)
    \\        } else {}
    \\        w2 = U64.from_le_bytes(input, $in_next) ?? 0
    \\        $acc = $acc.bitwise_or(w2)
    \\        $in_next = $in_next + 7 - w2.shr_zf_wrap(3).bitwise_and(7)
    \\        if $acc.bitwise_and(64) != 0 {
    \\            $done = 1
    \\        } else {}
    \\    }
    \\    $acc
    \\}
    \\
    \\main! : List(Str) => Try({}, [Exit(I8), ..])
    \\main! = |args| {
    \\    n = decode(Str.to_utf8(Str.join_with(args, ",")), 0)
    \\    echo!(Str.inspect(n))
    \\    Ok({})
    \\}
;

test "scratch: conjunction and post-merge refill both prove" {
    try harness.expectLirInspectionWithOptions(
        merge_fastloop_app,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countDecodeShape,
    );
    try std.testing.expect(counted.found_decode_proc);
    try std.testing.expectEqual(@as(usize, 0), counted.is_lt);
    try std.testing.expectEqual(@as(usize, 0), counted.is_gt);
    try std.testing.expectEqual(@as(usize, 0), counted.minus_checked);
}

// The real decode fastloop from roc-deflate's Inflate.roc, structurally
// identical (constants inlined, plain arguments), so the pass is exercised
// against the exact shape it exists to optimize.
const real_fastloop_app =
    \\inflate_block : List(U8), U64, U64, U64, List(U8), List(U32), U64, List(U32) -> Try({ out : List(U8), in_next : U64 }, [CorruptData, ..])
    \\inflate_block = |input, in_next0, bitbuf0, bitsleft0, out0, litlen_table, litlen_mask, offset_table| {
    \\    in_len = List.len(input)
    \\
    \\    var $in_next = in_next0
    \\    var $bitbuf = bitbuf0
    \\    var $bitsleft = bitsleft0
    \\    var $out = out0
    \\    var $done = 0.U64
    \\
    \\    var $entry = 0.U32
    \\    if $in_next + 24 <= in_len {
    \\        word0 = U64.from_le_bytes(input, $in_next) ?? 0
    \\        $bitbuf = $bitbuf.bitwise_or(word0.shl_wrap($bitsleft.to_u8_wrap()))
    \\        $in_next = $in_next + 7 - $bitsleft.shr_zf_wrap(3).bitwise_and(7)
    \\        $bitsleft = $bitsleft.bitwise_or(56)
    \\        $entry = (List.get(litlen_table, $bitbuf.bitwise_and(litlen_mask)) ?? 0)
    \\    } else {}
    \\    while $done == 0 and $in_next + 24 <= in_len {
    \\        var $saved_bitbuf = $bitbuf
    \\        var $consumed = $entry.bitwise_and(255).to_u64()
    \\        $bitbuf = $bitbuf.shr_zf_wrap($consumed.to_u8_wrap())
    \\        $bitsleft = $bitsleft - $consumed
    \\        if $entry.bitwise_and(0x4000) != 0 {
    \\            sub_mask = 1.U64.shl_wrap($entry.shr_zf_wrap(8).bitwise_and(63).to_u8_wrap()) - 1
    \\            sub_index = $entry.shr_zf_wrap(16).to_u64() + $bitbuf.bitwise_and(sub_mask)
    \\            $entry = (List.get(litlen_table, sub_index) ?? 0)
    \\            $saved_bitbuf = $bitbuf
    \\            $consumed = $entry.bitwise_and(255).to_u64()
    \\            $bitbuf = $bitbuf.shr_zf_wrap($consumed.to_u8_wrap())
    \\            $bitsleft = $bitsleft - $consumed
    \\        } else {}
    \\
    \\        var $pending = 1.U64
    \\        if $entry.bitwise_and(0x80000000) != 0 {
    \\            $out = List.append($out, $entry.shr_zf_wrap(16).to_u8_wrap())
    \\            $entry = (List.get(litlen_table, $bitbuf.bitwise_and(litlen_mask)) ?? 0)
    \\            $saved_bitbuf = $bitbuf
    \\            $consumed = $entry.bitwise_and(255).to_u64()
    \\            $bitbuf = $bitbuf.shr_zf_wrap($consumed.to_u8_wrap())
    \\            $bitsleft = $bitsleft - $consumed
    \\            if $entry.bitwise_and(0x80000000) != 0 {
    \\                $out = List.append($out, $entry.shr_zf_wrap(16).to_u8_wrap())
    \\                word3 = U64.from_le_bytes(input, $in_next) ?? 0
    \\                $bitbuf = $bitbuf.bitwise_or(word3.shl_wrap($bitsleft.to_u8_wrap()))
    \\                $in_next = $in_next + 7 - $bitsleft.shr_zf_wrap(3).bitwise_and(7)
    \\                $bitsleft = $bitsleft.bitwise_or(56)
    \\                $entry = (List.get(litlen_table, $bitbuf.bitwise_and(litlen_mask)) ?? 0)
    \\                $pending = 0
    \\            } else {}
    \\        } else {}
    \\
    \\        if $pending == 1 {
    \\            if $entry.bitwise_and(0x2000) != 0 {
    \\                $done = 1
    \\            } else {
    \\                len_codeword_bits = $entry.shr_zf_wrap(8).bitwise_and(255).to_u8_wrap()
    \\                len_mask = 1.U64.shl_wrap($consumed.to_u8_wrap()) - 1
    \\                length = $entry.shr_zf_wrap(16).to_u64()
    \\                    + $saved_bitbuf.bitwise_and(len_mask).shr_zf_wrap(len_codeword_bits)
    \\
    \\                if $bitsleft < 28 {
    \\                    word_r = U64.from_le_bytes(input, $in_next) ?? 0
    \\                    $bitbuf = $bitbuf.bitwise_or(word_r.shl_wrap($bitsleft.to_u8_wrap()))
    \\                    $in_next = $in_next + 7 - $bitsleft.shr_zf_wrap(3).bitwise_and(7)
    \\                    $bitsleft = $bitsleft.bitwise_or(56)
    \\                } else {}
    \\
    \\                var $off_entry = (List.get(offset_table, $bitbuf.bitwise_and(255)) ?? 0)
    \\                if $off_entry.bitwise_and(0x8000) != 0 {
    \\                    $bitbuf = $bitbuf.shr_zf_wrap(8)
    \\                    $bitsleft = $bitsleft - 8
    \\                    osm = 1.U64.shl_wrap($off_entry.shr_zf_wrap(8).bitwise_and(63).to_u8_wrap()) - 1
    \\                    osi = $off_entry.shr_zf_wrap(16).to_u64() + $bitbuf.bitwise_and(osm)
    \\                    $off_entry = (List.get(offset_table, osi) ?? 0)
    \\                } else {}
    \\                off_consumed = $off_entry.bitwise_and(255).to_u64()
    \\                off_codeword_bits = $off_entry.shr_zf_wrap(8).bitwise_and(255).to_u8_wrap()
    \\                off_mask = 1.U64.shl_wrap(off_consumed.to_u8_wrap()) - 1
    \\                offset = $off_entry.shr_zf_wrap(16).to_u64()
    \\                    + $bitbuf.bitwise_and(off_mask).shr_zf_wrap(off_codeword_bits)
    \\                $bitbuf = $bitbuf.shr_zf_wrap(off_consumed.to_u8_wrap())
    \\                $bitsleft = $bitsleft - off_consumed
    \\
    \\                out_len = List.len($out)
    \\                if offset > out_len or offset == 0 {
    \\                    return Err(CorruptData)
    \\                } else {}
    \\
    \\                word2 = U64.from_le_bytes(input, $in_next) ?? 0
    \\                $bitbuf = $bitbuf.bitwise_or(word2.shl_wrap($bitsleft.to_u8_wrap()))
    \\                $in_next = $in_next + 7 - $bitsleft.shr_zf_wrap(3).bitwise_and(7)
    \\                $bitsleft = $bitsleft.bitwise_or(56)
    \\                $entry = (List.get(litlen_table, $bitbuf.bitwise_and(litlen_mask)) ?? 0)
    \\
    \\                $out = match List.append_range_within($out, out_len - offset, length) {
    \\                    Ok(new_out) => new_out
    \\                    Err(_) => return Err(CorruptData)
    \\                }
    \\            }
    \\        } else {}
    \\    }
    \\    Ok({ out: $out, in_next: $in_next })
    \\}
    \\
    \\main! : List(Str) => Try({}, [Exit(I8), ..])
    \\main! = |args| {
    \\    bytes = Str.to_utf8(Str.join_with(args, ","))
    \\    tables = List.map(bytes, |b| b.to_u32())
    \\    r = inflate_block(bytes, 0, 0, 0, [], tables, 255, tables) ?? { out: [], in_next: 0 }
    \\    echo!(Str.inspect(List.len(r.out) + r.in_next))
    \\    Ok({})
    \\}
;

test "the deflate fastloop proves every refill guard" {
    try harness.expectLirInspectionWithOptions(
        real_fastloop_app,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countRealShape,
    );
    try std.testing.expect(counted.found_decode_proc);
    // The one surviving greater-than comparison is the match-offset
    // validation, which tests decoded data and must stay. Every refill
    // bounds test proved against the 24-byte margin. The fastloop's table
    // reads are tested once where it is entered, which guards a copy of
    // it. The validation runs on every pass through the fastloop, so it
    // is part of the loop and appears in both versions.
    try std.testing.expectEqual(@as(usize, 2), counted.is_gt);
}

fn countRealShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    counted = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "num_from_le_bytes_unchecked") < 3) continue;
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) {
            std.debug.print("\n===== real fastloop proc =====\n{s}\n", .{text});
        }
        counted = .{
            .found_decode_proc = true,
            .plus_checked = std.mem.count(u8, text, "num_int_add_crash_on_overflow"),
            .minus_checked = std.mem.count(u8, text, "num_int_sub_crash_on_overflow"),
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .is_gt = std.mem.count(u8, text, "num_is_gt("),
            .switches = std.mem.count(u8, text, "switch "),
        };
        return;
    }
}

var simd_concat_ops: usize = 0;
var simd_constant_concats: usize = 0;

fn countSimdConcatCounts(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    simd_concat_ops = 0;
    simd_constant_concats = 0;
    const buf = try std.testing.allocator.alloc(u8, 1 << 22);
    defer std.testing.allocator.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(std.testing.allocator, store, layouts, @fromBackingInt(@intCast(index)), &writer);
        simd_concat_ops += std.mem.count(u8, writer.buffered(), "low_level simd_concat_shift_bytes(");
        simd_constant_concats += std.mem.count(u8, writer.buffered(), " concat_count=");
    }
}

fn simdConcatApp(comptime count: []const u8) []const u8 {
    return
    \\main! : List(Str) => Try({}, [Exit(I8), ..])
    \\main! = |args| {
    \\    v = U8x16.splat(args.len().to_u8_wrap())
    ++ "\n    result = v.concat_shift_bytes(v.bitwise_not(), " ++ count ++ ")\n" ++
        \\    echo!(Str.inspect(result.to_u128_bits()))
        \\    Ok({})
        \\}
    ;
}

test "SIMD alignment records exact constant counts including endpoints" {
    inline for (.{ "0", "14", "16", "7 + 8" }) |count| {
        try harness.expectLirInspectionWithOptions(
            simdConcatApp(count),
            .{ .inline_mode = .wrappers, .prove_ranges = true },
            countSimdConcatCounts,
        );
        try std.testing.expect(simd_concat_ops > 0);
        try std.testing.expect(simd_constant_concats > 0);
    }
}

test "SIMD alignment keeps caller-dependent counts dynamic" {
    try harness.expectLirInspectionWithOptions(
        simdConcatApp("args.len().to_u8_wrap() % 17"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countSimdConcatCounts,
    );
    try std.testing.expect(simd_concat_ops > 0);
    try std.testing.expectEqual(@as(usize, 0), simd_constant_concats);
}

test "SIMD alignment does not specialize a changing loop count from its initial value" {
    try harness.expectLirInspectionWithOptions(
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    v = U8x16.splat(args.len().to_u8_wrap())
        \\    var $count = 0.U8
        \\    var $bits = 0.U128
        \\    while $count <= 16 {
        \\        $bits = $bits.bitwise_xor(v.concat_shift_bytes(v.bitwise_not(), $count).to_u128_bits())
        \\        $count = $count + 1
        \\    }
        \\    echo!(Str.inspect($bits))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countSimdConcatCounts,
    );
    try std.testing.expect(simd_concat_ops > 0);
    try std.testing.expectEqual(@as(usize, 0), simd_constant_concats);
}

var guarded_proc_survives: bool = false;

fn inspectGuardedWrapper(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    guarded_proc_survives = false;
    for (0..store.procSpecCount()) |index| {
        if (store.procDebugName(@fromBackingInt(@intCast(index)))) |name| {
            if (std.mem.eql(u8, name, "guarded")) guarded_proc_survives = true;
        }
    }
}

fn guardedWrapperApp(comptime body: []const u8) []const u8 {
    return "guarded : U64, U8 -> U64\nguarded = |x, n| " ++ body ++ "\n" ++
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    x = args.len().to_u64()
        \\    n = args.len().to_u8_wrap()
        \\    echo!(Str.inspect(guarded(x, n).bitwise_or(guarded(x, n + 1))))
        \\    Ok({})
        \\}
    ;
}

test "SIMD alignment prerequisite inlines checked wrappers with either crash arm" {
    inline for (.{
        "if n > 16 { crash \"count\" } else { x.shl_wrap(n) }",
        "if n <= 16 { x.shl_wrap(n) } else { crash \"count\" }",
    }) |body| {
        try harness.expectLirInspectionWithOptions(
            guardedWrapperApp(body),
            .{ .inline_mode = .wrappers },
            inspectGuardedWrapper,
        );
        try std.testing.expect(!guarded_proc_survives);
    }
}

test "wrapper inlining admits a guard whose arm returns an argument or a literal" {
    inline for (.{
        "if n > 16 { x } else { x.shl_wrap(n) }",
        "if n > 16 { 0 } else { x.shl_wrap(n) }",
    }) |body| {
        try harness.expectLirInspectionWithOptions(
            guardedWrapperApp(body),
            .{ .inline_mode = .wrappers },
            inspectGuardedWrapper,
        );
        try std.testing.expect(!guarded_proc_survives);
    }
}

test "a guard that recurses into itself stays a procedure" {
    try harness.expectLirInspectionWithOptions(
        guardedWrapperApp("if n == 0 { x } else { guarded(x.shl_wrap(1), n - 1) }"),
        .{ .inline_mode = .wrappers },
        inspectGuardedWrapper,
    );
    try std.testing.expect(guarded_proc_survives);
}

test "wrapper inlining admits a guard whose arms each pass through to one operation" {
    inline for (.{
        "if n > 16 { x.shr_zf_wrap(n) } else { x.shl_wrap(n) }",
        "x.bitwise_or(if n > 16 { x.shr_zf_wrap(n) } else { x.shl_wrap(n) })",
    }) |body| {
        try harness.expectLirInspectionWithOptions(
            guardedWrapperApp(body),
            .{ .inline_mode = .wrappers },
            inspectGuardedWrapper,
        );
        try std.testing.expect(!guarded_proc_survives);
    }
}

test "wrapper inlining keeps a body with its own bindings out" {
    inline for (.{
        "{ shifted = x.shl_wrap(n)\n    shifted.bitwise_or(x) }",
    }) |body| {
        try harness.expectLirInspectionWithOptions(
            guardedWrapperApp(body),
            .{ .inline_mode = .wrappers },
            inspectGuardedWrapper,
        );
        try std.testing.expect(guarded_proc_survives);
    }
}

const SharedGetShape = struct {
    found: bool = false,
    calls: usize = 0,
    get_unsafe: usize = 0,
    is_lt: usize = 0,
};

var shared_get_shape: SharedGetShape = .{};

fn countSharedGetShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    shared_get_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 20);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (!std.mem.eql(u8, name, "read")) continue;
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, proc_id, &writer);
        const text = writer.buffered();
        shared_get_shape = .{
            .found = true,
            .calls = std.mem.count(u8, text, "= call p"),
            .get_unsafe = std.mem.count(u8, text, "list_get_unsafe"),
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
        };
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== read proc =====\n{s}\n", .{text});
        return;
    }
}

// `List.get` on bytes serves two callers here, so it is not a single-use
// body; it still has to reach the reader as a guard and an unchecked read for
// the length guard to discharge that guard. `read` is called twice so that it
// stays a procedure of its own.
test "a shared checked List.get inlines at every site so a guard proves the read" {
    try harness.expectLirInspectionWithOptions(
        \\read : List(U8), U64 -> U64
        \\read = |tab, i| {
        \\    if List.len(tab) < 256 {
        \\        return 0
        \\    } else {
        \\    }
        \\    (List.get(tab, i.bitwise_and(255)) ?? 0).to_u64()
        \\}
        \\
        \\other : List(U8), U64 -> U64
        \\other = |tab, i| (List.get(tab, i) ?? 0).to_u64()
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    bytes = Str.to_utf8(Str.join_with(args, ","))
        \\    echo!(Str.inspect(read(bytes, args.len()) + read(bytes, 7) + other(bytes, 3)))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countSharedGetShape,
    );
    try std.testing.expect(shared_get_shape.found);
    try std.testing.expectEqual(@as(usize, 0), shared_get_shape.calls);
    try std.testing.expectEqual(@as(usize, 1), shared_get_shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 1), shared_get_shape.is_lt);
}

const MarkedShape = struct {
    found: bool = false,
    is_lt: usize = 0,
    is_gt: usize = 0,
    is_gte: usize = 0,
    unchecked_reads: usize = 0,
    get_unsafe: usize = 0,
};

var marked_shape: MarkedShape = .{};
var marked_op: []const u8 = "";

/// Count the comparisons and unchecked reads of the one proc that contains
/// `marked_op`, which each test picks so the proc under test is unambiguous.
fn countMarkedShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    marked_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, marked_op) == 0) continue;
        marked_shape = .{
            .found = true,
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .is_gt = std.mem.count(u8, text, "num_is_gt("),
            .is_gte = std.mem.count(u8, text, "num_is_gte("),
            .unchecked_reads = std.mem.count(u8, text, "num_from_le_bytes_unchecked"),
            .get_unsafe = std.mem.count(u8, text, "list_get_unsafe"),
        };
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== marked proc =====\n{s}\n", .{text});
        return;
    }
}

// Two cursors walk one buffer eight bytes at a time. The guard bounds the
// string cursor plus the limit by the length once; every read's index is a
// sum sharing an operand with that guarded sum, so the loop head's
// `len + 8 <= max_len` bounds the string-side read, and `match_at < str_at`
// bounds the match-side read below it.
test "a guard on one sum bounds every read whose index is a sum sharing its operand" {
    marked_op = "num_from_le_bytes_unchecked";
    try harness.expectLirInspectionWithOptions(
        \\ext : List(U8), U64, U64, U64 -> U64
        \\ext = |input, str_at, match_at, max_len| {
        \\    if str_at + max_len > List.len(input) or match_at >= str_at {
        \\        return 0
        \\    } else {
        \\    }
        \\    var $len = 0.U64
        \\    while $len + 8 <= max_len {
        \\        s = U64.from_le_bytes(input, str_at.plus_wrap($len)) ?? 0
        \\        m = U64.from_le_bytes(input, match_at.plus_wrap($len)) ?? 0
        \\        if s != m {
        \\            return $len
        \\        } else {
        \\        }
        \\        $len = $len.plus_wrap(8)
        \\    }
        \\    $len
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    bytes = Str.to_utf8(Str.join_with(args, ","))
        \\    echo!(Str.inspect(ext(bytes, args.len(), 1, 40)))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 2), marked_shape.unchecked_reads);
    // Both reads' length tests and bound tests folded; only the guard's own
    // comparisons remain.
    try std.testing.expectEqual(@as(usize, 0), marked_shape.is_lt);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_gt);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_gte);
}

// The read's index is the sum `a + b`, and `b`'s bound comes through
// another sum, `b + k`: the first guard caps that sum, which states its
// facts while `k` is unbounded, the second guard then bounds `k`, and the
// read proves only if the sum's facts are restated with `k`'s bound. `read` is
// called twice so that it stays a procedure of its own.
test "a guard on a sum bounds the operand of another sum whose index it shares" {
    marked_op = "num_from_le_bytes_unchecked";
    try harness.expectLirInspectionWithOptions(
        \\read : List(U8), U64, U64, U64 -> U64
        \\read = |input, a, b, k| {
        \\    capped = b + k
        \\    if capped > 100 {
        \\        return 0
        \\    } else {
        \\    }
        \\    if k < 5 {
        \\        return 0
        \\    } else {
        \\    }
        \\    if a + 103 > List.len(input) {
        \\        return 0
        \\    } else {
        \\    }
        \\    U64.from_le_bytes(input, a.plus_wrap(b)) ?? 0
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    bytes = Str.to_utf8(Str.join_with(args, ","))
        \\    echo!(Str.inspect(read(bytes, args.len(), 1, 7) + read(bytes, 1, args.len(), 9)))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.unchecked_reads);
    // The read's length test folded; only the guards' own comparisons remain.
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_lt);
    try std.testing.expectEqual(@as(usize, 2), marked_shape.is_gt);
}

// The table grows by one per iteration and is read `len` back from its end
// for every candidate length from three up to a bound of at most 258: the
// entry guard makes `258 <= length` an invariant the append preserves, and
// the candidate loop's counter places `len` in [3, 258], so the read's
// subtraction and bounds test both fold.
test "an append per iteration keeps a length lower bound that proves a read back from the end" {
    marked_op = "num_int_add_wrap";
    try harness.expectLirInspectionWithOptions(
        \\fill : List(U32), U64, List(U32) -> List(U32)
        \\fill = |costs_0, block_length, lens| {
        \\    var $costs = costs_0
        \\    if List.len($costs) < 258 {
        \\        return $costs
        \\    } else {
        \\    }
        \\    var $cur = block_length
        \\    while $cur != 0 {
        \\        $cur = $cur.minus_wrap(1)
        \\        this_len = (List.get(lens, $cur) ?? 0).to_u64()
        \\        if this_len > 258 or this_len < 3 {
        \\            return $costs
        \\        } else {
        \\        }
        \\        count = this_len - 2
        \\        var $best = 0.U32
        \\        var $k = 0.U64
        \\        while $k < count {
        \\            len = $k.plus_wrap(3)
        \\            prev = List.get($costs, List.len($costs).minus_wrap(len)) ?? 0
        \\            $best = $best.plus_wrap(prev)
        \\            $k = $k.plus_wrap(1)
        \\        }
        \\        $costs = List.append($costs, $best)
        \\    }
        \\    $costs
        \\}
        \\
        \\tail : List(U32), U32 -> List(U32)
        \\tail = |xs, x| List.append(xs, x)
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    lens = List.repeat(3.U32, 300)
        \\    costs = fill(List.repeat(0.U32, 300), args.len(), lens)
        \\    echo!(Str.inspect(List.len(tail(costs, 1))))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    // The outer loop counts `cur` down to zero and appends once per pass,
    // so a test of the table's spare capacity guards a copy of its body
    // whose append is unchecked. Each version reads unchecked twice.
    try std.testing.expectEqual(@as(usize, 4), marked_shape.get_unsafe);
    // Seven `<` tests remain: the entry guard, and in each version of the
    // outer body the `lens` read's bounds test (nothing bounds `cur` by
    // that length), the `this_len < 3` guard, and the candidate loop's
    // head. The read back from the end of the growing table proved in
    // both versions, so its bounds test is gone.
    try std.testing.expectEqual(@as(usize, 7), marked_shape.is_lt);
}

// `i <= n` and `i != n` together place `i` strictly below `n`, which the
// guard placed strictly below the length.
test "an inequality edge tightens a non-strict ordering into a proven bounds test" {
    marked_op = "list_get_unsafe";
    try harness.expectLirInspectionWithOptions(
        \\pick : List(U32), U64, U64 -> U32
        \\pick = |xs, i, n| {
        \\    if n >= List.len(xs) or i > n {
        \\        return 0
        \\    } else {
        \\    }
        \\    if i != n {
        \\        List.get(xs, i) ?? 0
        \\    } else {
        \\        0
        \\    }
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    xs = List.repeat(7.U32, 20)
        \\    echo!(Str.inspect(pick(xs, args.len(), 5)))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 0), marked_shape.is_lt);
}

// Equality asserts both orderings: `i == n` under `n < length` bounds `i`.
test "an equality edge carries the other side's bound to the compared value" {
    marked_op = "list_get_unsafe";
    try harness.expectLirInspectionWithOptions(
        \\pick : List(U32), U64, U64 -> U32
        \\pick = |xs, i, n| {
        \\    if n >= List.len(xs) {
        \\        return 0
        \\    } else {
        \\    }
        \\    if i == n {
        \\        List.get(xs, i) ?? 0
        \\    } else {
        \\        0
        \\    }
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    xs = List.repeat(7.U32, 20)
        \\    echo!(Str.inspect(pick(xs, args.len(), 5)))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 0), marked_shape.is_lt);
}

// The table's length invariant is established at the outer loop, and the
// read that needs it sits after an inner loop that never touches the table.
// The merge after the inner loop only keeps what both of its edges bind, so
// the inner loop's body has to carry the table's entry binding for the read
// to prove.
test "a length invariant survives an inner loop that never touches the table" {
    marked_op = "num_int_add_wrap";
    try harness.expectLirInspectionWithOptions(
        \\fill : List(U32), U64, List(U32) -> List(U32)
        \\fill = |costs_0, block_length, lens| {
        \\    var $costs = costs_0
        \\    if List.len($costs) < 258 {
        \\        return $costs
        \\    } else {
        \\    }
        \\    var $cur = block_length
        \\    while $cur != 0 {
        \\        $cur = $cur.minus_wrap(1)
        \\        var $best = 0.U32
        \\        var $k = 0.U64
        \\        while $k < 8 {
        \\            $best = $best.plus_wrap(List.get(lens, $k) ?? 0)
        \\            $k = $k.plus_wrap(1)
        \\        }
        \\        prev = List.get($costs, List.len($costs).minus_wrap(1)) ?? 0
        \\        $costs = List.append($costs, $best.plus_wrap(prev))
        \\    }
        \\    $costs
        \\}
        \\
        \\tail : List(U32), U32 -> List(U32)
        \\tail = |xs, x| List.append(xs, x)
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    lens = List.repeat(3.U32, 300)
        \\    costs = fill(List.repeat(0.U32, 300), args.len(), lens)
        \\    echo!(Str.inspect(List.len(tail(costs, 1))))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    // The outer loop counts `cur` down to zero and appends once per pass,
    // so a test of the table's spare capacity guards a copy of its body
    // whose append is unchecked. In each version of the outer body, the
    // inner loop stops at a literal, so a test of `lens` against it guards
    // a copy of that loop that reads `lens` unchecked, and the rest of the
    // pass runs after the inner loop has exited, so both inner versions
    // share it: each outer version reads `lens` twice and the table once.
    try std.testing.expectEqual(@as(usize, 6), marked_shape.get_unsafe);
    // Seven `<` tests remain: the entry guard, and in each version of the
    // outer body the inner loop's head in both inner versions and the
    // `lens` read's bounds test in the inner loop as written. The read one
    // back from the end of the table proved.
    try std.testing.expectEqual(@as(usize, 7), marked_shape.is_lt);
}

// A guard on `pos + span` against the length, with `span` known to be at
// least five, bounds `pos` itself five below the length: the sum's operand
// facts take the path's bounds on the other operand into account, so the
// four-byte reads at `pos` and `pos + 1` need no bounds test.
test "a guarded sum bounds its operand by the other operand's proven floor" {
    marked_op = "num_from_le_bytes_unchecked";
    try harness.expectLirInspectionWithOptions(
        \\hash_pair : List(U8), U64, U64 -> U32
        \\hash_pair = |input, pos, span| {
        \\    if pos + span > List.len(input) or span < 5 {
        \\        return 0
        \\    } else {
        \\    }
        \\    a = U32.from_le_bytes(input, pos) ?? 0
        \\    b = U32.from_le_bytes(input, pos.plus_wrap(1)) ?? 0
        \\    a.bitwise_xor(b)
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    bytes = Str.to_utf8(Str.join_with(args, ","))
        \\    echo!(Str.inspect(hash_pair(bytes, 1, args.len())))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 2), marked_shape.unchecked_reads);
    // Both reads' length tests and bound tests folded; the guard's `>` and
    // `<` remain.
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_lt);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_gt);
}

// The candidate length starts at three and only grows, so it never reaches
// zero and the read `len` back from the table's end stays inside the table
// as long as `len` stays below the table's length: the loop parameter's
// lower bound has to cross the merge for the subtraction and the read to
// prove without rewriting the loop around a counter.
test "a loop parameter keeps its lower bound so a read back from a table's end proves" {
    marked_op = "num_int_add_wrap";
    try harness.expectLirInspectionWithOptions(
        \\scan : List(U32), U64, List(U32) -> U32
        \\scan = |costs, block_length, lens| {
        \\    if List.len(costs) < 258 {
        \\        return 0
        \\    } else {
        \\    }
        \\    var $best = 0.U32
        \\    var $cur = block_length
        \\    while $cur != 0 {
        \\        $cur = $cur.minus_wrap(1)
        \\        this_len = (List.get(lens, $cur) ?? 0).to_u64()
        \\        if this_len > 258 {
        \\            return $best
        \\        } else {
        \\        }
        \\        var $len = 3.U64
        \\        while $len <= this_len {
        \\            prev = List.get(costs, List.len(costs).minus_wrap($len)) ?? 0
        \\            $best = $best.plus_wrap(prev)
        \\            $len = $len.plus_wrap(1)
        \\        }
        \\    }
        \\    $best
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    lens = List.repeat(3.U32, 300)
        \\    echo!(Str.inspect(scan(List.repeat(0.U32, 300), args.len(), lens)))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 2), marked_shape.get_unsafe);
    // Three `<` tests remain: the entry guard, the `lens` read's bounds
    // test, and nothing else from the inner loop: its head is a `<=` and
    // the read back from the end proved.
    try std.testing.expectEqual(@as(usize, 2), marked_shape.is_lt);
}

// The hash-chain search's "longer match" loop: the head keeps the length in
// hand below the nice length, the guard keeps the nice length within the
// readable span past the position, and the length in hand is at least four
// on entry, so the four-byte probe just past it inside the nested chain
// walk is provably in bounds.
test "a nested chain walk's probe past the length in hand proves from the outer loop's head" {
    marked_op = "num_from_le_bytes_unchecked";
    try harness.expectLirInspectionWithOptions(
        \\search : List(U8), List(U16), U64, U64, U64, U64, U16 -> U64
        \\search = |input, tab, in_next, best_len_in, max_len, nice_len, node_in| {
        \\    if in_next + max_len > List.len(input) or nice_len > max_len or List.len(tab) < 32768 {
        \\        return 0
        \\    } else {
        \\    }
        \\    var $best_len = best_len_in
        \\    var $done = 0.U64
        \\    var $node = node_in
        \\    if $best_len < 4 {
        \\        $best_len = 4
        \\    } else {
        \\    }
        \\    if $done == 0 {
        \\        while $done == 0 and $best_len < nice_len {
        \\            var $cand = 0.U64
        \\            while True {
        \\                probe = U32.from_le_bytes(input, in_next.plus_wrap($best_len).minus_wrap(3)) ?? 0
        \\                if probe == 7 {
        \\                    $cand = 1
        \\                    break
        \\                } else {
        \\                }
        \\                $node = List.get(tab, $node.to_u64().bitwise_and(32767)) ?? 0
        \\                if $node == 0 {
        \\                    $done = 1
        \\                    break
        \\                } else {
        \\                }
        \\            }
        \\            if $done == 0 {
        \\                $best_len = $best_len.plus_wrap($cand)
        \\            } else {
        \\            }
        \\        }
        \\    } else {
        \\    }
        \\    $best_len
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    bytes = Str.to_utf8(Str.join_with(args, ","))
        \\    tab = List.repeat(1.U16, 32768)
        \\    echo!(Str.inspect(search(bytes, tab, 2, 4, args.len(), 8, 5)))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.unchecked_reads);
    // Only the guard's two `>` tests remain: the probe's length test and
    // bound test both folded.
    try std.testing.expectEqual(@as(usize, 2), marked_shape.is_gt);
}

// repro for https://github.com/roc-lang/roc/issues/12010
// The loop runs `level` from 0 through 12, so `pick`'s `level >= 10` test is
// true on the last three iterations and must survive as a real comparison.
test "a loop parameter bounded by its loop head keeps a test it does not decide" {
    marked_op = "num_is_lte(";
    try harness.expectLirInspectionWithOptions(
        \\pick : U64 -> Try(U64, [Bug])
        \\pick = |level| {
        \\    limit = if level == 0 { 5000 } else if level * 4 >= 55 { 0 } else { 55 }
        \\    if limit > 1000 {
        \\        Ok(0)
        \\    } else if level >= 10 {
        \\        Ok(10)
        \\    } else {
        \\        Ok(2)
        \\    }
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |_args| {
        \\    var $level = 0.U64
        \\    while $level <= 12 {
        \\        parser = pick($level) ?? 99
        \\        echo!("${$level.to_str()}:${parser.to_str()}")
        \\        $level = $level + 1
        \\    }
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    // The one `>=` left is `level >= 10`. `level * 4 >= 55` folds soundly,
    // since the loop head bounds `level` by 12 inside the body.
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_gte);
}

const BareCompareShape = struct {
    found: bool = false,
    is_lt: usize = 0,
    switches: usize = 0,
    checked_arithmetic: bool = true,
};
var bare_compare_shape: BareCompareShape = .{};

fn countBareCompareShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    bare_compare_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(index)));
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, proc_id, &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "num_bitwise_and(") == 0) continue;
        bare_compare_shape = .{
            .found = true,
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .switches = std.mem.count(u8, text, "switch "),
            .checked_arithmetic = store.getProcSpecImmediate(proc_id).shapes.checked_arithmetic,
        };
        return;
    }
}

test "a comparison a mask decides folds in a body with no branch and no checked arithmetic" {
    try harness.expectLirInspectionWithOptions(
        \\masked_small : U64 -> Bool
        \\masked_small = |n| n.bitwise_and(7) < 8
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    first = masked_small(args.len())
        \\    second = masked_small(Str.count_utf8_bytes(Str.join_with(args, ",")))
        \\    echo!("${Str.inspect(first)} ${Str.inspect(second)}")
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countBareCompareShape,
    );
    try std.testing.expect(bare_compare_shape.found);
    // The comparison is the only statement of the body the prover can
    // decide: nothing else there admits the body to the range phase.
    try std.testing.expectEqual(@as(usize, 0), bare_compare_shape.switches);
    try std.testing.expect(!bare_compare_shape.checked_arithmetic);
    // The mask bounds the left operand by 7, so `< 8` is a constant.
    try std.testing.expectEqual(@as(usize, 0), bare_compare_shape.is_lt);
}

// The matchfinders' extension: the length starts at a caller-given count,
// the first four words run against a bound of their own below the limit,
// and a byte loop finishes. The entry guard bounds the string cursor plus
// the limit once, so every word read on either side is a sum sharing an
// operand with that guarded sum, and all of them prove.
test "the match extension proves every word read on both sides against its entry guard" {
    marked_op = "num_from_le_bytes_unchecked";
    try harness.expectLirInspectionWithOptions(
        \\lz_extend : List(U8), U64, U64, U64, U64 -> U64
        \\lz_extend = |input, str_at, match_at, start_len, max_len| {
        \\    if str_at + max_len > List.len(input) or match_at >= str_at {
        \\        crash "match window outside the input"
        \\    } else {
        \\    }
        \\    var $len = start_len
        \\    four_words_end = $len + 32
        \\    if four_words_end <= max_len {
        \\        while $len + 8 <= four_words_end {
        \\            s = U64.from_le_bytes(input, str_at.plus_wrap($len)) ?? 0
        \\            d = (U64.from_le_bytes(input, match_at.plus_wrap($len)) ?? 0).bitwise_xor(s)
        \\            if d != 0 {
        \\                return $len.plus_wrap(d.count_trailing_zero_bits().to_u64().shr_zf_wrap(3))
        \\            } else {
        \\            }
        \\            $len = $len.plus_wrap(8)
        \\        }
        \\    } else {
        \\    }
        \\    while $len + 8 <= max_len {
        \\        s = U64.from_le_bytes(input, str_at.plus_wrap($len)) ?? 0
        \\        d = (U64.from_le_bytes(input, match_at.plus_wrap($len)) ?? 0).bitwise_xor(s)
        \\        if d != 0 {
        \\            return $len.plus_wrap(d.count_trailing_zero_bits().to_u64().shr_zf_wrap(3))
        \\        } else {
        \\        }
        \\        $len = $len.plus_wrap(8)
        \\    }
        \\    while $len < max_len
        \\        and (List.get(input, str_at.plus_wrap($len)) ?? 0) == (List.get(input, match_at.plus_wrap($len)) ?? 0) {
        \\        $len = $len.plus_wrap(1)
        \\    }
        \\    $len
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    bytes = Str.to_utf8(Str.join_with(args, ","))
        \\    echo!(Str.inspect(lz_extend(bytes, args.len(), 1, 4, 40)))
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 4), marked_shape.unchecked_reads);
    try std.testing.expectEqual(@as(usize, 2), marked_shape.get_unsafe);
    // Every read's length test and bound test folded; the comparisons left
    // are the guard's own and the loops' conditions.
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_lt);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_gt);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_gte);
}

const RuleCounts = struct {
    found: bool = false,
    add_crash: usize = 0,
    add_proven: usize = 0,
    sub_crash: usize = 0,
    sub_proven: usize = 0,
    div_checked: usize = 0,
    div_plain: usize = 0,
    rem_checked: usize = 0,
    rem_plain: usize = 0,
    is_lt: usize = 0,
    is_lte: usize = 0,
    is_eq: usize = 0,
};

var rule_marker: []const u8 = "";
var rule_counts: RuleCounts = .{};

fn countRule(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    rule_counts = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 20);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, rule_marker) == 0) continue;
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== rule proc =====\n{s}\n", .{text});
        rule_counts = .{
            .found = true,
            .add_crash = std.mem.count(u8, text, "num_int_add_crash_on_overflow("),
            .add_proven = std.mem.count(u8, text, "num_int_add_proven_cannot_overflow("),
            .sub_crash = std.mem.count(u8, text, "num_int_sub_crash_on_overflow("),
            .sub_proven = std.mem.count(u8, text, "num_int_sub_proven_cannot_overflow("),
            .div_checked = std.mem.count(u8, text, "num_div_trunc_by_checked("),
            .div_plain = std.mem.count(u8, text, "num_div_trunc_by("),
            .rem_checked = std.mem.count(u8, text, "num_rem_by_checked("),
            .rem_plain = std.mem.count(u8, text, "num_rem_by("),
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .is_lte = std.mem.count(u8, text, "num_is_lte("),
            .is_eq = std.mem.count(u8, text, "num_is_eq("),
        };
        return;
    }
}

/// The checks left in the procedure containing `marker` after range proving
/// an app whose `main!` echoes `call`.
fn ruleCounts(comptime body: []const u8, comptime call: []const u8, marker: []const u8) (harness.LowerToLirHarnessError || error{TestExpectedTrue})!RuleCounts {
    rule_marker = marker;
    try harness.expectLirInspectionWithOptions(
        arithmeticApp(body, call),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countRule,
    );
    try std.testing.expect(rule_counts.found);
    return rule_counts;
}

const two_bytes = "calc(List.len(_args).to_u8_wrap(), List.len(_args).to_u8_wrap())";
const three_bytes = "calc(List.len(_args).to_u8_wrap(), List.len(_args).to_u8_wrap(), List.len(_args).to_u8_wrap())";
const one_byte = "calc(List.len(_args).to_u8_wrap())";

test "a comparison that puts a saturating difference above zero bounds what is below it" {
    const read_app = struct {
        fn source(comptime compare: []const u8) []const u8 {
            return "calc : List(U8), U64 -> U8\n" ++
                "calc = |bytes, i| {\n" ++
                "    limit = List.len(bytes).minus_saturated(7)\n" ++
                "    if i " ++ compare ++ " limit { List.get(bytes, i + 6) ?? 0 } else { 0 }\n" ++
                "}\n";
        }
    };
    const call = "calc(Str.to_utf8(Str.join_with(_args, \",\")), List.len(_args))";
    // `i < limit` makes the limit at least one, where it is `len - 7`, so the
    // read's bounds test folds and only the comparison itself remains.
    const below = try ruleCounts(read_app.source("<"), call, "num_int_sub_overflows(");
    try std.testing.expectEqual(@as(usize, 1), below.is_lt);
    try std.testing.expectEqual(@as(usize, 0), below.is_lte);
    try std.testing.expectEqual(@as(usize, 1), below.add_proven);
    // `i <= limit` allows a limit of zero, where `len` may be below seven, so
    // the read keeps its bounds test.
    const at_most = try ruleCounts(read_app.source("<="), call, "num_int_sub_overflows(");
    try std.testing.expectEqual(@as(usize, 1), at_most.is_lte);
    try std.testing.expectEqual(@as(usize, 1), at_most.is_lt);
}

test "a saturating sum is at least each operand when its bound is the type's highest" {
    const proven = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a.plus_saturated(b) - a\n", two_bytes, "num_int_add_overflows(");
    try std.testing.expectEqual(@as(usize, 1), proven.sub_proven);
    try std.testing.expectEqual(@as(usize, 0), proven.sub_crash);
    // A bound below an operand's range is not at least that operand.
    const capped = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| (if a.plus_overflows(b) { 100 } else { a.plus_wrap(b) }) - a\n", two_bytes, "num_int_add_overflows(");
    try std.testing.expectEqual(@as(usize, 1), capped.sub_crash);
}

test "an overflow predicate's true edge asserts the ordering that overflowing means" {
    const sub = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| if a.minus_overflows(b) { b - a } else { 0 }\n", two_bytes, "num_int_sub_overflows(");
    try std.testing.expectEqual(@as(usize, 1), sub.sub_proven);
    const sub_unrelated = try ruleCounts("calc : U8, U8, U8 -> U8\ncalc = |a, b, c| if a.minus_overflows(b) { c - a } else { 0 }\n", three_bytes, "num_int_sub_overflows(");
    try std.testing.expectEqual(@as(usize, 1), sub_unrelated.sub_crash);

    const add = try ruleCounts("calc : U8 -> U8\ncalc = |a| if a.plus_overflows(200) { a - 56 } else { 0 }\n", one_byte, "num_int_add_overflows(");
    try std.testing.expectEqual(@as(usize, 1), add.sub_proven);
    const add_short = try ruleCounts("calc : U8 -> U8\ncalc = |a| if a.plus_overflows(200) { a - 57 } else { 0 }\n", one_byte, "num_int_add_overflows(");
    try std.testing.expectEqual(@as(usize, 1), add_short.sub_crash);

    const mul = try ruleCounts("calc : U8 -> U8\ncalc = |a| if a.times_overflows(16) { a - 16 } else { 0 }\n", one_byte, "num_int_mul_overflows(");
    try std.testing.expectEqual(@as(usize, 1), mul.sub_proven);
    const mul_short = try ruleCounts("calc : U8 -> U8\ncalc = |a| if a.times_overflows(16) { a - 17 } else { 0 }\n", one_byte, "num_int_mul_overflows(");
    try std.testing.expectEqual(@as(usize, 1), mul_short.sub_crash);
}

test "a division by a divisor proven nonzero runs unchecked" {
    const nonzero = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a // b.bitwise_or(1)\n", two_bytes, "num_div_trunc_by");
    try std.testing.expectEqual(@as(usize, 0), nonzero.div_checked);
    try std.testing.expectEqual(@as(usize, 1), nonzero.div_plain);
    const unknown = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a // b\n", two_bytes, "num_div_trunc_by");
    try std.testing.expectEqual(@as(usize, 1), unknown.div_checked);

    const rem_nonzero = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a % b.bitwise_or(1)\n", two_bytes, "num_rem_by");
    try std.testing.expectEqual(@as(usize, 0), rem_nonzero.rem_checked);
    try std.testing.expectEqual(@as(usize, 1), rem_nonzero.rem_plain);
}

test "a quotient is at most its dividend and a surviving division proves its divisor nonzero" {
    const quotient = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a - a // b\n", two_bytes, "num_div_trunc_by");
    try std.testing.expectEqual(@as(usize, 1), quotient.sub_proven);
    const other = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| b - a // b\n", two_bytes, "num_div_trunc_by");
    try std.testing.expectEqual(@as(usize, 1), other.sub_crash);

    const divisor = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| {\n    q = a // b\n    q.bitwise_or(b - 1)\n}\n", two_bytes, "num_div_trunc_by");
    try std.testing.expectEqual(@as(usize, 1), divisor.sub_proven);
    const past_one = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| {\n    q = a // b\n    q.bitwise_or(b - 2)\n}\n", two_bytes, "num_div_trunc_by");
    try std.testing.expectEqual(@as(usize, 1), past_one.sub_crash);
}

test "a remainder is below its divisor" {
    const constant = try ruleCounts("calc : U8 -> U8\ncalc = |a| a % 16 + 240\n", one_byte, "num_rem_by");
    try std.testing.expectEqual(@as(usize, 1), constant.add_proven);
    const wider = try ruleCounts("calc : U8 -> U8\ncalc = |a| a % 17 + 240\n", one_byte, "num_rem_by");
    try std.testing.expectEqual(@as(usize, 1), wider.add_crash);

    const dynamic = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| b - a % b\n", two_bytes, "num_rem_by");
    try std.testing.expectEqual(@as(usize, 1), dynamic.sub_proven);
    const unrelated = try ruleCounts("calc : U8, U8, U8 -> U8\ncalc = |a, b, c| c - a % b\n", three_bytes, "num_rem_by");
    try std.testing.expectEqual(@as(usize, 1), unrelated.sub_crash);
}

test "a remainder bounds its divisor only where the remainder ran" {
    // Mapping an empty list never runs the closure's remainder, so the
    // divisor can still be zero after the map: `n == 0` stays beside the
    // loops' own exit tests, which the control without it counts alone.
    const skipped = try ruleCounts("calc : List(U64) -> Bool\ncalc = |xs| {\n    n = xs.len()\n    _ys = xs.map(|i| i % n)\n    n == 0\n}\n", "calc(List.map(_args, Str.count_utf8_bytes))", "num_rem_by");
    const exits_only = try ruleCounts("calc : List(U64) -> Bool\ncalc = |xs| {\n    n = xs.len()\n    _ys = xs.map(|i| i % n)\n    Bool.False\n}\n", "calc(List.map(_args, Str.count_utf8_bytes))", "num_rem_by");
    try std.testing.expectEqual(exits_only.is_eq + 1, skipped.is_eq);
    // Every path to the test runs the remainder, so its divisor is nonzero
    // there even past a merge.
    const dominated = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| {\n    r = a % b\n    c = if a > 3 { r } else { a }\n    if b == 0 { 1 } else { c }\n}\n", two_bytes, "num_rem_by");
    try std.testing.expectEqual(@as(usize, 0), dominated.is_eq);
    // A loop after the remainder keeps its ordering with the divisor, so
    // `b - r` in the body is proven in the loop as written. `c - r` is not:
    // the loop's entry tests `r <= c` once, the copy that test guards
    // subtracts unchecked, and the loop as written keeps its check. The
    // copy also repeats the one checked subtraction neither version proves.
    const looped = try ruleCounts("calc : U8, U8, U8 -> U8\ncalc = |a, b, _c| {\n    r = a % b\n    var $acc = 0\n    for x in [a, b] {\n        $acc = $acc.bitwise_xor(x.bitwise_and(b - r))\n    }\n    $acc\n}\n", three_bytes, "num_rem_by");
    const looped_unrelated = try ruleCounts("calc : U8, U8, U8 -> U8\ncalc = |a, b, c| {\n    r = a % b\n    var $acc = 0\n    for x in [a, b] {\n        $acc = $acc.bitwise_xor(x.bitwise_and(c - r))\n    }\n    $acc\n}\n", three_bytes, "num_rem_by");
    try std.testing.expectEqual(looped_unrelated.sub_proven, looped.sub_proven);
    try std.testing.expectEqual(looped_unrelated.sub_crash, looped.sub_crash + 2);
    try std.testing.expectEqual(looped_unrelated.is_lte, looped.is_lte + 1);
}

test "a right shift is at most its operand and a left shift by a constant scales its range" {
    const right = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, n| a - a.shr_zf_wrap(n)\n", two_bytes, "num_shift_right_zf_by(");
    try std.testing.expectEqual(@as(usize, 1), right.sub_proven);
    const left = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, n| a - a.shl_wrap(n)\n", two_bytes, "num_shift_left_by(");
    try std.testing.expectEqual(@as(usize, 1), left.sub_crash);

    const scaled = try ruleCounts("calc : U8 -> U8\ncalc = |a| a.bitwise_and(15).shl_wrap(4) + 15\n", one_byte, "num_shift_left_by(");
    try std.testing.expectEqual(@as(usize, 1), scaled.add_proven);
    const overflowing = try ruleCounts("calc : U8 -> U8\ncalc = |a| a.bitwise_and(31).shl_wrap(4) + 15\n", one_byte, "num_shift_left_by(");
    try std.testing.expectEqual(@as(usize, 1), overflowing.add_crash);
}

test "bitwise or, xor, and not bound their results by their operands' ranges" {
    const or_lower = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a.bitwise_or(b) - a\n", two_bytes, "num_bitwise_or(");
    try std.testing.expectEqual(@as(usize, 1), or_lower.sub_proven);
    const xor_lower = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a.bitwise_xor(b) - a\n", two_bytes, "num_bitwise_xor(");
    try std.testing.expectEqual(@as(usize, 1), xor_lower.sub_crash);

    const xor_range = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a.bitwise_and(15).bitwise_xor(b.bitwise_and(7)) + 240\n", two_bytes, "num_bitwise_xor(");
    try std.testing.expectEqual(@as(usize, 1), xor_range.add_proven);
    const xor_wide = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a.bitwise_and(31).bitwise_xor(b.bitwise_and(7)) + 240\n", two_bytes, "num_bitwise_xor(");
    try std.testing.expectEqual(@as(usize, 1), xor_wide.add_crash);

    const not_range = try ruleCounts("calc : U8 -> U8\ncalc = |a| a.bitwise_or(240).bitwise_not() + 240\n", one_byte, "num_bitwise_not(");
    try std.testing.expectEqual(@as(usize, 1), not_range.add_proven);
    const not_wide = try ruleCounts("calc : U8 -> U8\ncalc = |a| a.bitwise_or(224).bitwise_not() + 240\n", one_byte, "num_bitwise_not(");
    try std.testing.expectEqual(@as(usize, 1), not_wide.add_crash);
}

test "a bit count is at most its operand's width and an absolute difference at most the operands' spread" {
    const count = try ruleCounts("calc : U8 -> U8\ncalc = |a| a.count_one_bits() + 247\n", one_byte, "num_count_one_bits(");
    try std.testing.expectEqual(@as(usize, 1), count.add_proven);
    const count_over = try ruleCounts("calc : U8 -> U8\ncalc = |a| a.count_one_bits() + 248\n", one_byte, "num_count_one_bits(");
    try std.testing.expectEqual(@as(usize, 1), count_over.add_crash);

    const diff = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a.bitwise_and(15).abs_diff(b.bitwise_and(15)) + 240\n", two_bytes, "num_abs_diff(");
    try std.testing.expectEqual(@as(usize, 1), diff.add_proven);
    const diff_wide = try ruleCounts("calc : U8, U8 -> U8\ncalc = |a, b| a.bitwise_and(31).abs_diff(b.bitwise_and(15)) + 240\n", two_bytes, "num_abs_diff(");
    try std.testing.expectEqual(@as(usize, 1), diff_wide.add_crash);
}

/// `probe` is called twice so that it stays a procedure of its own.
fn operandwiseSumApp(comptime len_guard: []const u8) []const u8 {
    return "probe : List(U8), U64, U64, U64, U64 -> U64\n" ++
        "probe = |input, cur, back, limit, len| {\n" ++
        "    if cur + limit > List.len(input) or " ++ len_guard ++ " {\n" ++
        "        return 0\n" ++
        "    } else {\n" ++
        "    }\n" ++
        "    cand = cur.minus_saturated(back)\n" ++
        "    (List.get(input, cand.plus_wrap(len)) ?? 0).to_u64()\n" ++
        "}\n" ++
        "\n" ++
        "main! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
        "main! = |args| {\n" ++
        "    bytes = Str.to_utf8(Str.join_with(args, \",\"))\n" ++
        "    echo!(Str.inspect(probe(bytes, args.len(), 3, args.len() + 2, 7) + probe(bytes, 9, args.len(), 5, args.len())))\n" ++
        "    Ok({})\n" ++
        "}\n";
}

// The read's index sums two values no other sum shares: a candidate at or
// before the current position, by its saturating subtract, and a length
// below the limit. The guard bounds the current position plus the limit by
// the length, so the index is below it operand by operand. With the length
// allowed to reach the limit the index can reach the length, and the read
// keeps its bounds test.
test "a guard on one sum bounds a read whose index sums values each bounded by one of its operands" {
    marked_op = "list_get_unsafe";
    try harness.expectLirInspectionWithOptions(
        operandwiseSumApp("len > limit"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    const unproven = marked_shape;
    try harness.expectLirInspectionWithOptions(
        operandwiseSumApp("len >= limit"),
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countMarkedShape,
    );
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(unproven.is_lt - 1, marked_shape.is_lt);
}

const HoistShape = struct {
    found: bool = false,
    /// Loop heads and bounds tests.
    is_lt: usize = 0,
    is_gte: usize = 0,
    /// Hoisted length tests: nothing else in these programs lowers to `<=`.
    is_lte: usize = 0,
    get_unsafe: usize = 0,
};

var hoist_shape: HoistShape = .{};

/// Count the comparisons and unchecked reads of the one proc that xors,
/// which each program below does in the loop under test.
fn countHoistShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    hoist_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "num_bitwise_xor(") == 0) continue;
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== hoist proc =====\n{s}\n", .{text});
        hoist_shape = .{
            .found = true,
            .is_lt = std.mem.count(u8, text, "num_is_lt("),
            .is_gte = std.mem.count(u8, text, "num_is_gte("),
            .is_lte = std.mem.count(u8, text, "num_is_lte("),
            .get_unsafe = std.mem.count(u8, text, "list_get_unsafe("),
        };
        return;
    }
}

/// The shape of `walk` after range proving an app that calls it twice, so
/// it stays a procedure of its own.
fn hoistShape(comptime walk: []const u8, comptime call: []const u8) (harness.LowerToLirHarnessError || error{TestExpectedTrue})!HoistShape {
    try harness.expectLirInspectionWithOptions(
        walk ++
            "\nmain! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
            "main! = |args| {\n" ++
            "    bytes = Str.to_utf8(Str.join_with(args, \",\"))\n" ++
            "    n = List.len(args)\n" ++
            "    echo!(Str.inspect((" ++ call ++ ", " ++ call ++ ")))\n" ++
            "    Ok({})\n" ++
            "}\n",
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countHoistShape,
    );
    try std.testing.expect(hoist_shape.found);
    return hoist_shape;
}

// The loop stops at `limit`, which nothing relates to the list's length, so
// the read tests its index on every pass. One test of `limit` against the
// length where the loop is entered decides that test for the whole loop.
test "a read stopped at a local bound is tested once where its loop is entered" {
    const shape = try hoistShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, limit| {
        \\    var $i = 0.U64
        \\    var $acc = 0.U8
        \\    while $i < limit {
        \\        $acc = $acc.bitwise_xor(List.get(list, $i) ?? 7)
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)");
    // The guard's one test, and the loop twice.
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 2), shape.get_unsafe);
    // The loop keeps its head and its bounds test; the copy keeps only its
    // head.
    try std.testing.expectEqual(@as(usize, 3), shape.is_lt);
}

// The list is a parameter of the loop: every pass replaces it with the
// result of an overwrite, which keeps its length, so the bound the entry
// test states still holds on every later pass.
test "a carried list its loop only overwrites keeps the bound its entry test states" {
    const shape = try hoistShape(
        \\walk : List(U8), U64 -> List(U8)
        \\walk = |list, start| {
        \\    var $i = start
        \\    var $out = list
        \\    while $i < 16 {
        \\        $out = match List.get($out, $i) {
        \\            Ok(old) => List.set($out, $i, old.bitwise_xor(1)) ?? $out
        \\            Err(_) => $out
        \\        }
        \\        $i = $i.plus_wrap(3)
        \\    }
        \\    $out
        \\}
        \\
    , "walk(bytes, n)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    // Loop append promotion already runs this loop in two versions, one
    // for a list it owns, and the guard copies the owned one. All three
    // keep their head; only the two that are not the guard's copy keep the
    // read's bounds test, which also covers the write.
    try std.testing.expectEqual(@as(usize, 5), shape.is_lt);
}

// A tail-recursive walk's limit is an argument every recursive call passes
// along unchanged, so it is a parameter of the loop that the loop never
// rebinds, and the entry test may read it.
test "a tail-recursive walk's pass-through limit is a bound its entry test reads" {
    const shape = try hoistShape(
        \\walk : List(U8), U64, U64 -> List(U8)
        \\walk = |list, i, limit| {
        \\    if i >= limit {
        \\        list
        \\    } else {
        \\        next = match List.get(list, i) {
        \\            Ok(old) => List.set(list, i, old.bitwise_xor(1)) ?? list
        \\            Err(_) => list
        \\        }
        \\        walk(next, i.plus_wrap(2), limit)
        \\    }
        \\}
        \\
    , "walk(bytes, 0, n)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    // The head of each of the three versions (see the test above).
    try std.testing.expectEqual(@as(usize, 3), shape.is_gte);
    // The two versions that are not the guard's copy keep the bounds test.
    try std.testing.expectEqual(@as(usize, 2), shape.is_lt);
}

// Two lists walked by one index that stops at the first one's length: the
// second list's read asks whether it is at least as long as the first.
test "a second list read at the first one's index is tested against the first one's length" {
    const shape = try hoistShape(
        \\walk : List(U8), List(U8) -> U8
        \\walk = |xs, ys| {
        \\    count = List.len(xs)
        \\    var $i = 0.U64
        \\    var $acc = 0.U8
        \\    while $i < count {
        \\        $acc = $acc.bitwise_xor(List.get(xs, $i) ?? 1).bitwise_xor(List.get(ys, $i) ?? 2)
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "walk(bytes, List.repeat(3.U8, n))");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 4), shape.get_unsafe);
    // `xs` is read unchecked in both versions; only the loop itself tests
    // the read of `ys`.
    try std.testing.expectEqual(@as(usize, 3), shape.is_lt);
}

// An append makes the carried list one longer, so a lower bound on its
// length survives the pass and the read keeps its entry test.
test "a carried list its loop appends to keeps the bound its entry test states" {
    const shape = try hoistShape(
        \\walk : List(U8), U64 -> List(U8)
        \\walk = |list, limit| {
        \\    var $i = 0.U64
        \\    var $out = list
        \\    while $i < limit {
        \\        $out = List.append($out, (List.get($out, $i) ?? 9).bitwise_xor(1))
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $out
        \\}
        \\
    , "walk(bytes, n)");
    // The append's own capacity test in the loop and in its copy, and the
    // guard's test.
    try std.testing.expectEqual(@as(usize, 3), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 2), shape.get_unsafe);
    // Both heads, and the loop's bounds test.
    try std.testing.expectEqual(@as(usize, 3), shape.is_lt);
}

// Dropping an item shortens the carried list, so a bound that held where
// the loop was entered says nothing about a later pass: no test is hoisted
// and the loop is not copied.
test "a carried list its loop shortens asks for no entry test" {
    const shape = try hoistShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, limit| {
        \\    var $i = 0.U64
        \\    var $rest = list
        \\    var $acc = 0.U8
        \\    while $i < limit {
        \\        $acc = $acc.bitwise_xor(List.get($rest, $i) ?? 7)
        \\        $rest = List.drop_last($rest, 1)
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)");
    // The one `<=` is the drop's own.
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 2), shape.is_lt);
}

// The loop lowers its own bound, so the bound where the loop is entered is
// not the one a later pass compares against.
test "a bound its loop rebinds asks for no entry test" {
    const shape = try hoistShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, start| {
        \\    var $i = 0.U64
        \\    var $limit = start
        \\    var $acc = 0.U8
        \\    while $i < $limit {
        \\        $acc = $acc.bitwise_xor(List.get(list, $i) ?? 7)
        \\        $limit = $limit.shr_zf_wrap($acc.bitwise_and(1))
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.get_unsafe);
}

// Nothing in the loop compares against a length, so no test would remove
// anything and the loop is emitted once.
test "a loop with no indexed check is not copied" {
    const shape = try hoistShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, limit| {
        \\    var $i = 0.U64
        \\    var $acc = List.len(list).to_u8_wrap()
        \\    while $i < limit {
        \\        $acc = $acc.bitwise_xor($i.to_u8_wrap())
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.is_lt);
}

// The loop already stops at the list's own length, which decides the read:
// there is nothing left for an entry test to decide.
test "a loop stopped at its list's own length is not copied" {
    const shape = try hoistShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, start| {
        \\    var $i = start
        \\    var $acc = 0.U8
        \\    while $i < List.len(list) {
        \\        $acc = $acc.bitwise_xor(List.get(list, $i) ?? 7)
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 1), shape.is_lt);
}

// Only a loop that encloses no other loop is copied: the inner loop's read
// is tested where the inner loop is entered, and the outer loop's own read
// stays checked.
test "a loop that encloses another is not copied and the inner one is" {
    const shape = try hoistShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, limit| {
        \\    var $i = 0.U64
        \\    var $acc = 0.U8
        \\    while $i < limit {
        \\        $acc = $acc.bitwise_xor(List.get(list, $i) ?? 7)
        \\        var $j = 0.U64
        \\        while $j < limit {
        \\            $acc = $acc.bitwise_xor(List.get(list, $j) ?? 5)
        \\            $j = $j.plus_wrap(1)
        \\        }
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    // The outer read once, the inner read in the inner loop and its copy.
    try std.testing.expectEqual(@as(usize, 3), shape.get_unsafe);
}

const ExitShape = struct {
    found: bool = false,
    one_bits: usize = 0,
    leading_zeros: usize = 0,
    is_lte: usize = 0,
    get_unsafe: usize = 0,
    unsafe_appends: usize = 0,
};

var exit_shape: ExitShape = .{};
var exit_marker: []const u8 = "";

/// Count, in the one proc that contains `exit_marker`, the operations the
/// programs below run after their loops and the ones that show a loop was
/// emitted twice.
fn countExitShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    exit_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, exit_marker) == 0) continue;
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== exit proc =====\n{s}\n", .{text});
        exit_shape = .{
            .found = true,
            .one_bits = std.mem.count(u8, text, "num_count_one_bits("),
            .leading_zeros = std.mem.count(u8, text, "num_count_leading_zero_bits("),
            .is_lte = std.mem.count(u8, text, "num_is_lte("),
            .get_unsafe = std.mem.count(u8, text, "list_get_unsafe("),
            .unsafe_appends = std.mem.count(u8, text, "list_append_unsafe("),
        };
        return;
    }
}

fn exitShape(comptime walk: []const u8, comptime call: []const u8, marker: []const u8, options: harness.LirLoweringOptions) (harness.LowerToLirHarnessError || error{TestExpectedTrue})!ExitShape {
    exit_marker = marker;
    try harness.expectLirInspectionWithOptions(
        walk ++
            "\nmain! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
            "main! = |args| {\n" ++
            "    bytes = Str.to_utf8(Str.join_with(args, \",\"))\n" ++
            "    n = List.len(args)\n" ++
            "    echo!(Str.inspect((" ++ call ++ ", " ++ call ++ ")))\n" ++
            "    Ok({})\n" ++
            "}\n",
        options,
        countExitShape,
    );
    try std.testing.expect(exit_shape.found);
    return exit_shape;
}

// The loop is guarded and copied, and the statement after it is reached
// only once the loop has exited, so both versions continue into the one
// copy of it.
test "the statements after a guarded loop are emitted once" {
    const shape = try exitShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, limit| {
        \\    var $i = 0.U64
        \\    var $acc = 0.U8
        \\    while $i < limit {
        \\        $acc = $acc.bitwise_xor(List.get(list, $i) ?? 7)
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    bits = $acc.count_one_bits()
        \\    bits.plus_wrap(bits.shr_zf_wrap(1)).bitwise_and(15)
        \\}
        \\
    , "walk(bytes, n)", "num_bitwise_xor(", .{ .inline_mode = .wrappers, .prove_ranges = true });
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 2), shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 1), shape.one_bits);
}

// The loop leaves by an early return and by its head. Each exit's
// statements are emitted once and entered from both versions of the loop.
test "each exit of a guarded loop with two exits is emitted once" {
    const shape = try exitShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, limit| {
        \\    var $i = 0.U64
        \\    var $acc = 0.U8
        \\    while $i < limit {
        \\        byte = List.get(list, $i) ?? 7
        \\        if byte == 0 {
        \\            bits = $acc.count_one_bits()
        \\            return bits.plus_wrap(bits.shr_zf_wrap(1)).bitwise_and(15)
        \\        } else {
        \\        }
        \\        $acc = $acc.bitwise_xor(byte)
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    zeros = $acc.count_leading_zero_bits()
        \\    zeros.plus_wrap(zeros.shr_zf_wrap(1)).bitwise_and(15)
        \\}
        \\
    , "walk(bytes, n)", "num_bitwise_xor(", .{ .inline_mode = .wrappers, .prove_ranges = true });
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 2), shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 1), shape.one_bits);
    try std.testing.expectEqual(@as(usize, 1), shape.leading_zeros);
}

// Loop append promotion runs this loop in two versions, one for a list it
// owns. The statement after the loop is not part of either.
test "the statements after an ownership-versioned loop are emitted once" {
    const shape = try exitShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, start| {
        \\    var $i = start
        \\    var $out = list
        \\    while $i < 16 {
        \\        $out = match List.get($out, $i) {
        \\            Ok(old) => List.set($out, $i, old.bitwise_xor(1)) ?? $out
        \\            Err(_) => $out
        \\        }
        \\        $i = $i.plus_wrap(3)
        \\    }
        \\    bits = List.len($out).to_u8_wrap().count_one_bits()
        \\    bits.plus_wrap(bits.shr_zf_wrap(1)).bitwise_and(15)
        \\}
        \\
    , "walk(bytes, n)", "num_bitwise_xor(", .{ .inline_mode = .wrappers });
    // One read per version of the loop.
    try std.testing.expectEqual(@as(usize, 2), shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 1), shape.one_bits);
}

// The counted fill is versioned on its spare capacity. The statement after
// it is not part of either version.
test "the statements after a slack-versioned loop are emitted once" {
    const shape = try exitShape(
        \\fill : U64, U8 -> U8
        \\fill = |count, x| {
        \\    var $out = List.with_capacity(count)
        \\    var $i = 0
        \\    while $i < count {
        \\        $out = List.append($out, x)
        \\        $i = $i + 1
        \\    }
        \\    bits = List.len($out).to_u8_wrap().count_one_bits()
        \\    bits.plus_wrap(bits.shr_zf_wrap(1)).bitwise_and(15)
        \\}
        \\
        \\tail : List(U8), U8 -> U64
        \\tail = |xs, x| List.len(List.append(xs, x))
        \\
    , "fill(n, 3).to_u64() + tail(bytes, 4)", "list_with_capacity", .{ .inline_mode = .wrappers });
    // The checked append of the loop as promoted and the unchecked one of
    // its copy.
    try std.testing.expectEqual(@as(usize, 2), shape.unsafe_appends);
    try std.testing.expectEqual(@as(usize, 1), shape.one_bits);
}

const StrideShape = struct {
    found: bool = false,
    add_crash: usize = 0,
    add_proven: usize = 0,
    sub_crash: usize = 0,
    sub_proven: usize = 0,
    mul_crash: usize = 0,
    mul_proven: usize = 0,
    /// Hoisted tests: nothing else in these programs lowers to `<=`.
    is_lte: usize = 0,
};

var stride_shape: StrideShape = .{};

/// Count the arithmetic and hoisted tests of the one proc that xors, which
/// each program below does in the loop under test.
fn countStrideShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    stride_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, "num_bitwise_xor(") == 0) continue;
        if (std.c.getenv("RANGE_PROVE_DUMP") != null) std.debug.print("\n===== stride proc =====\n{s}\n", .{text});
        stride_shape = .{
            .found = true,
            .add_crash = std.mem.count(u8, text, "num_int_add_crash_on_overflow("),
            .add_proven = std.mem.count(u8, text, "num_int_add_proven_cannot_overflow("),
            .sub_crash = std.mem.count(u8, text, "num_int_sub_crash_on_overflow("),
            .sub_proven = std.mem.count(u8, text, "num_int_sub_proven_cannot_overflow("),
            .mul_crash = std.mem.count(u8, text, "num_int_mul_crash_on_overflow("),
            .mul_proven = std.mem.count(u8, text, "num_int_mul_proven_cannot_overflow("),
            .is_lte = std.mem.count(u8, text, "num_is_lte("),
        };
        return;
    }
}

/// The shape of `stride` after range proving an app that calls it twice, so
/// it stays a procedure of its own.
fn strideShape(comptime stride: []const u8, comptime call: []const u8) (harness.LowerToLirHarnessError || error{TestExpectedTrue})!StrideShape {
    try harness.expectLirInspectionWithOptions(
        stride ++
            "\nmain! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
            "main! = |args| {\n" ++
            "    n = List.len(args)\n" ++
            "    echo!(Str.inspect((" ++ call ++ ", " ++ call ++ ")))\n" ++
            "    Ok({})\n" ++
            "}\n",
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countStrideShape,
    );
    try std.testing.expect(stride_shape.found);
    return stride_shape;
}

// The loop keeps its counter below a literal and adds a step it never
// changes, so one test of the step where the loop is entered bounds the sum
// on every pass.
test "a checked step of a counter its loop bounds is tested once where the loop is entered" {
    const shape = try strideShape(
        \\stride : U64, U64 -> U64
        \\stride = |start, step| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i < 1000 {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    // The loop as written keeps its check; the copy's addition is proved.
    try std.testing.expectEqual(@as(usize, 1), shape.add_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.add_proven);
}

// The same for a narrower counter: the test compares the widened step
// against what is left below the type's highest value.
test "a checked step of a byte counter is tested against the byte range" {
    const shape = try strideShape(
        \\stride : U8, U8 -> U8
        \\stride = |start, step| {
        \\    var $i = start
        \\    var $acc = 0.U8
        \\    while $i < 200 {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n.to_u8_wrap(), n.to_u8_wrap().plus_wrap(3))");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.add_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.add_proven);
}

// The loop changes its own step, so the step where the loop is entered is
// not the one a later pass adds.
test "a step its loop rebinds asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64 -> U64
        \\stride = |start, first| {
        \\    var $i = start
        \\    var $step = first
        \\    var $acc = 0.U64
        \\    while $i < 1000 {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + $step
        \\        $step = $step.plus_wrap($acc.bitwise_and(1)).plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.add_crash);
    try std.testing.expectEqual(@as(usize, 0), shape.add_proven);
}

// Nothing bounds the counter, so no limit on the step bounds the sum.
test "a counter its loop does not bound asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |start, step, passes| {
        \\    var $i = start
        \\    var $left = passes
        \\    var $acc = 0.U64
        \\    while $left != 0 {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + step
        \\        $left = $left.minus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3, 5)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.add_crash);
    try std.testing.expectEqual(@as(usize, 0), shape.add_proven);
}

// The counter is kept below a local that may be the type's highest value,
// which bounds the counter only by one less than that: no ceiling, and no
// test.
test "a counter bounded by a full-range local asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |start, step, limit| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i < limit {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3, n + 1000)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.add_crash);
    try std.testing.expectEqual(@as(usize, 0), shape.add_proven);
}

// Only unsigned integers of at most 64 bits are tracked, so a signed
// counter asks for nothing.
test "a signed counter asks for no entry test" {
    const shape = try strideShape(
        \\stride : I64, I64 -> I64
        \\stride = |start, step| {
        \\    var $i = start
        \\    var $acc = 0.I64
        \\    while $i < 1000 {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i + step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n.to_i64_wrap(), n.to_i64_wrap() + 3)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 0), shape.add_proven);
}

// A loop that reads a list at a stepped index asks for a length test and a
// limit test, and both guard the one copy.
test "a length test and a limit test guard one copy of a loop" {
    const shape = try strideShape(
        \\stride : List(U8), U64, U64 -> U8
        \\stride = |list, start, step| {
        \\    var $i = start
        \\    var $acc = 0.U8
        \\    while $i < 1000 {
        \\        $acc = $acc.bitwise_xor(List.get(list, $i) ?? 7)
        \\        $i = $i + step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(Str.to_utf8(Str.join_with(args, \",\")), n, n + 3)");
    try std.testing.expectEqual(@as(usize, 2), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.add_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.add_proven);
}

// The loop keeps its counter above a local and subtracts a step it never
// changes, so one test of the step against that local where the loop is
// entered keeps the difference from passing zero on every pass.
test "a checked countdown above a local floor is tested once where the loop is entered" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |start, step, floor| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i > floor {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n + 50, n + 3, n + 7)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_proven);
}

// The same above a literal: the counter is at least 101 in the loop, so the
// test compares the step against 101.
test "a checked countdown above a literal floor is tested against the least the counter can be" {
    const shape = try strideShape(
        \\stride : U64, U64 -> U64
        \\stride = |start, step| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i > 100 {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n + 500, n + 3)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_proven);
}

// The same for a narrower counter.
test "a checked countdown of a byte counter is tested once where the loop is entered" {
    const shape = try strideShape(
        \\stride : U8, U8, U8 -> U8
        \\stride = |start, step, floor| {
        \\    var $i = start
        \\    var $acc = 0.U8
        \\    while $i > floor {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n.to_u8_wrap().plus_wrap(50), n.to_u8_wrap().plus_wrap(3), n.to_u8_wrap().plus_wrap(7))");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_proven);
}

// Neither operand of the difference changes in the loop, so the loop's entry
// compares the two.
test "a checked difference of two values a loop never changes is tested once where the loop is entered" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |count, high, low| {
        \\    var $i = 0.U64
        \\    var $acc = 0.U64
        \\    while $i < count {
        \\        $acc = $acc.bitwise_xor($i).plus_wrap(high - low)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n + 4, n + 90, n + 5)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_proven);
}

// The loop's own test keeps the counter at or above the step, which proves
// the difference with no test where the loop is entered.
test "a countdown its own test proves asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64 -> U64
        \\stride = |start, step| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i > step {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n + 50, n + 3)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 0), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_proven);
}

// The loop changes its own step, so the step where the loop is entered is
// not the one a later pass subtracts.
test "a subtracted step its loop rebinds asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |start, first, floor| {
        \\    var $i = start
        \\    var $step = first
        \\    var $acc = 0.U64
        \\    while $i > floor {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - $step
        \\        $step = $step.plus_wrap($acc.bitwise_and(1)).plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n + 50, n + 3, n + 7)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 0), shape.sub_proven);
}

// Nothing keeps the counter above anything, so no test of the step keeps
// the difference from passing zero.
test "a countdown its loop does not bound asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |start, step, passes| {
        \\    var $i = start
        \\    var $left = passes
        \\    var $acc = 0.U64
        \\    while $left != 0 {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - step
        \\        $left = $left.shr_zf_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n + 50, n + 3, 5)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 0), shape.sub_proven);
}

// The loop keeps its counter above a local it changes on every pass, which
// the loop's entry cannot compare the step against. The counter is still
// never zero, so the test compares the step against one.
test "a countdown above a floor its loop rebinds is tested against one" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |start, step, first| {
        \\    var $i = start
        \\    var $floor = first
        \\    var $acc = 0.U64
        \\    while $i > $floor {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - step
        \\        $floor = $floor.plus_wrap($acc.bitwise_and(1))
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n + 50, n + 1, n + 7)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_proven);
}

// Only unsigned integers of at most 64 bits are tracked, so a signed
// countdown asks for nothing.
test "a signed countdown asks for no entry test" {
    const shape = try strideShape(
        \\stride : I64, I64, I64 -> I64
        \\stride = |start, step, floor| {
        \\    var $i = start
        \\    var $acc = 0.I64
        \\    while $i > floor {
        \\        $acc = $acc.bitwise_xor($i)
        \\        $i = $i - step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n.to_i64_wrap() + 50, n.to_i64_wrap() + 3, n.to_i64_wrap() + 7)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 0), shape.sub_proven);
}

// The loop keeps its counter below a literal and multiplies it by a value it
// never changes, so one test of that value where the loop is entered bounds
// the product on every pass.
test "a checked product of a counter its loop bounds is tested once where the loop is entered" {
    const shape = try strideShape(
        \\stride : U64, U64 -> U64
        \\stride = |start, scale| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i < 1000 {
        \\        $acc = $acc.bitwise_xor($i * scale)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3)");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_proven);
}

// The same for a narrower counter: the test compares the widened value
// against the type's highest value divided by the counter's ceiling.
test "a checked product of a U16 counter is tested against the U16 range" {
    const shape = try strideShape(
        \\stride : U16, U16 -> U16
        \\stride = |start, scale| {
        \\    var $i = start
        \\    var $acc = 0.U16
        \\    while $i < 100 {
        \\        $acc = $acc.bitwise_xor($i * scale)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n.to_u16_wrap(), n.to_u16_wrap().plus_wrap(3))");
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_proven);
}

// A counter that is at most one multiplies to at most the other operand,
// which fits with no test.
test "a product of a counter that is at most one needs no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64 -> U64
        \\stride = |start, scale| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i < 2 {
        \\        $acc = $acc.bitwise_xor($i * scale)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 0), shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_proven);
}

// The loop changes the value it multiplies by, so the value where the loop
// is entered is not the one a later pass multiplies by.
test "a multiplier its loop rebinds asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64 -> U64
        \\stride = |start, first| {
        \\    var $i = start
        \\    var $scale = first
        \\    var $acc = 0.U64
        \\    while $i < 1000 {
        \\        $acc = $acc.bitwise_xor($i * $scale)
        \\        $i = $i + 1
        \\        $scale = $scale.plus_wrap($acc.bitwise_and(1)).plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 0), shape.mul_proven);
}

// Nothing bounds the counter, so no limit on the other operand bounds the
// product.
test "a product of a counter its loop does not bound asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |start, scale, passes| {
        \\    var $i = start
        \\    var $left = passes
        \\    var $acc = 0.U64
        \\    while $left != 0 {
        \\        $acc = $acc.bitwise_xor($i * scale)
        \\        $i = $i.plus_wrap(1)
        \\        $left = $left.minus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3, 5)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 0), shape.mul_proven);
}

// The counter is kept below a local that may be the type's highest value,
// which gives the counter no literal ceiling to divide by: no test.
test "a product of a counter bounded by a full-range local asks for no entry test" {
    const shape = try strideShape(
        \\stride : U64, U64, U64 -> U64
        \\stride = |start, scale, limit| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i < limit {
        \\        $acc = $acc.bitwise_xor($i * scale)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3, n + 1000)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 0), shape.mul_proven);
}

// Only unsigned integers of at most 64 bits are tracked, so a signed
// product asks for nothing.
test "a signed product asks for no entry test" {
    const shape = try strideShape(
        \\stride : I64, I64 -> I64
        \\stride = |start, scale| {
        \\    var $i = start
        \\    var $acc = 0.I64
        \\    while $i < 1000 {
        \\        $acc = $acc.bitwise_xor($i * scale)
        \\        $i = $i + 1
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n.to_i64_wrap(), n.to_i64_wrap() + 3)");
    try std.testing.expectEqual(@as(usize, 0), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 0), shape.mul_proven);
}

// A sum, a difference and a product in one loop each ask for their own test,
// and all three guard the one copy.
test "a sum, a difference and a product are tested together for one copy of a loop" {
    const shape = try strideShape(
        \\stride : U64, U64, U64, U64 -> U64
        \\stride = |start, step, scale, back| {
        \\    var $i = start
        \\    var $acc = 0.U64
        \\    while $i < 1000 {
        \\        $acc = $acc.bitwise_xor($i * scale).bitwise_xor(scale - back)
        \\        $i = $i + step
        \\    }
        \\    $acc
        \\}
        \\
    , "stride(n, n + 3, n + 5, n + 2)");
    try std.testing.expectEqual(@as(usize, 3), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.add_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.add_proven);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.sub_proven);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_crash);
    try std.testing.expectEqual(@as(usize, 1), shape.mul_proven);
}

// The loop leaves by a `break` that assigns the variable it accumulates
// into and by its head. Both exits run on into the same code after the
// loop, which assigns the variable again. That code is one exit that both
// lead to; it is emitted once and takes the variable's value from
// whichever version of the loop ran.
test "code after a guarded loop that two exits run into and that reassigns a variable is emitted once" {
    const shape = try exitShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, limit| {
        \\    var $acc = 0.U8
        \\    var $i = 0.U64
        \\    while $i < limit {
        \\        byte = List.get(list, $i) ?? 7
        \\        if byte == 9 {
        \\            $acc = $acc.plus_wrap(1)
        \\            break
        \\        } else {
        \\        }
        \\        $acc = $acc.bitwise_xor(byte)
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    if $acc > 100 {
        \\        $acc = $acc.count_one_bits()
        \\    } else {
        \\        $acc = $acc.plus_wrap(3)
        \\    }
        \\    $acc = $acc.plus_wrap($acc.shr_zf_wrap(1)).bitwise_and(15)
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)", "num_bitwise_xor(", .{ .inline_mode = .wrappers, .prove_ranges = true });
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 2), shape.get_unsafe);
    try std.testing.expectEqual(@as(usize, 1), shape.one_bits);
}

// The same shape under loop append promotion's ownership versioning.
test "code after an ownership-versioned loop that two exits run into and that reassigns a variable is emitted once" {
    const shape = try exitShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, start| {
        \\    var $i = start
        \\    var $out = list
        \\    var $acc = 0.U8
        \\    while $i < 16 {
        \\        old = List.get($out, $i) ?? 7
        \\        if old == 9 {
        \\            $acc = $acc.plus_wrap(1)
        \\            break
        \\        } else {
        \\        }
        \\        $out = List.set($out, $i, old.bitwise_xor(1)) ?? $out
        \\        $acc = $acc.plus_wrap(old)
        \\        $i = $i.plus_wrap(3)
        \\    }
        \\    if $acc > 100 {
        \\        $acc = $acc.count_one_bits()
        \\    } else {
        \\        $acc = $acc.plus_wrap(List.len($out).to_u8_wrap())
        \\    }
        \\    $acc = $acc.plus_wrap($acc.shr_zf_wrap(1)).bitwise_and(15)
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)", "num_bitwise_xor(", .{ .inline_mode = .wrappers });
    try std.testing.expectEqual(@as(usize, 1), shape.one_bits);
}

// And under its slack versioning, whose loop has the one exit.
test "code after a slack-versioned loop that reassigns a variable the loop assigns is emitted once" {
    const shape = try exitShape(
        \\fill : U64, U8 -> U8
        \\fill = |count, x| {
        \\    var $out = List.with_capacity(count)
        \\    var $i = 0
        \\    var $acc = x
        \\    while $i < count {
        \\        $out = List.append($out, $acc)
        \\        $acc = $acc.plus_wrap(3)
        \\        $i = $i + 1
        \\    }
        \\    if $acc > 100 {
        \\        $acc = $acc.count_one_bits()
        \\    } else {
        \\        $acc = $acc.plus_wrap(List.len($out).to_u8_wrap())
        \\    }
        \\    $acc = $acc.plus_wrap($acc.shr_zf_wrap(1)).bitwise_and(15)
        \\    $acc
        \\}
        \\
        \\tail : List(U8), U8 -> U64
        \\tail = |xs, x| List.len(List.append(xs, x))
        \\
    , "fill(n, 3).to_u64() + tail(bytes, 4)", "list_with_capacity", .{ .inline_mode = .wrappers });
    try std.testing.expectEqual(@as(usize, 2), shape.unsafe_appends);
    try std.testing.expectEqual(@as(usize, 1), shape.one_bits);
}

// The code after the inner loop assigns a variable the outer loop reads on
// its next pass. It hands the outer loop the value in the outer loop's own
// parameter, so what it leaves in the local it was handed is dead and the
// code is still one shared exit.
test "code after an inner loop that reassigns a variable the outer loop reads is emitted once" {
    const shape = try exitShape(
        \\walk : List(U8), U64 -> U8
        \\walk = |list, limit| {
        \\    var $pass = 0.U64
        \\    var $acc = 0.U8
        \\    while $pass < 3 {
        \\        var $i = 0.U64
        \\        while $i < limit {
        \\            byte = List.get(list, $i) ?? 7
        \\            if byte == 9 {
        \\                $acc = $acc.plus_wrap(1)
        \\                break
        \\            } else {
        \\            }
        \\            $acc = $acc.bitwise_xor(byte)
        \\            $i = $i.plus_wrap(1)
        \\        }
        \\        if $acc > 100 {
        \\            $acc = $acc.count_one_bits()
        \\        } else {
        \\            $acc = $acc.plus_wrap(3)
        \\        }
        \\        $acc = $acc.plus_wrap($acc.shr_zf_wrap(1)).bitwise_and(15)
        \\        $pass = $pass.plus_wrap(1)
        \\    }
        \\    $acc
        \\}
        \\
    , "walk(bytes, n)", "num_bitwise_xor(", .{ .inline_mode = .wrappers, .prove_ranges = true });
    try std.testing.expectEqual(@as(usize, 1), shape.is_lte);
    try std.testing.expectEqual(@as(usize, 1), shape.one_bits);
}

/// The range prover's work on an app whose `main!` echoes `call`, summed
/// over the app's procedures. `countMarkedShape` records the shape of the
/// procedure holding `marked_op`.
fn proverWork(comptime body: []const u8, comptime call: []const u8) harness.LowerToLirHarnessError!lir.RangeProve.WorkStats {
    var metrics: lir.CheckedPipeline.WorkMetrics = .{};
    try harness.expectLirInspectionWithOptions(
        body ++
            "\nmain! : List(Str) => Try({}, [Exit(I8), ..])\n" ++
            "main! = |args| {\n" ++
            "    bytes = Str.to_utf8(Str.join_with(args, \",\"))\n" ++
            "    echo!(Str.inspect(" ++ call ++ "))\n" ++
            "    Ok({})\n" ++
            "}\n",
        .{ .inline_mode = .wrappers, .prove_ranges = true, .work_metrics_out = &metrics },
        countMarkedShape,
    );
    return metrics.range_prove;
}

// Each pass reads the list's length at its top and appends three items, so
// the back edge proves the new length is at least that read plus three. The
// read is a local the loop's body defines, so the bound is no candidate for
// an invariant of the head: the loop assumes nothing it cannot verify, and
// no sum refresh meets a bound that says a value is below itself and runs
// to its pass cap.
test "a bound against a length read inside the loop is not assumed of the loop's list" {
    marked_op = "list_append_unsafe";
    const work = try proverWork(
        \\fill : List(U8), U64 -> List(U8)
        \\fill = |acc, n| {
        \\    if n == 0 {
        \\        acc
        \\    } else {
        \\        len = List.len(acc)
        \\        next = if len > n { acc.append(7) } else { acc.append(9) }
        \\        b = (len + n).to_u8_wrap()
        \\        fill(next.append(b).append(2), n - 1)
        \\    }
        \\}
        \\
    , "List.len(fill(bytes, 5))");
    try std.testing.expect(marked_shape.found);
    try std.testing.expectEqual(@as(usize, 0), work.capped_refreshes);
    // `fill` proves in seven rounds, and one visits the app's root, whose
    // match on what `main!` returns is folded by then. Assuming the bound
    // costs an extra round in which thirty refreshes are capped.
    try std.testing.expectEqual(@as(usize, 8), work.rounds);
}

// The mapped list is read through an alias on the arm that leaves the
// mapping loop, and that alias names the list's length for the pass that is
// ending. The back edge's append puts the new length one above it, which is
// a bound against a local the loop's body defines although its cycle does
// not, and it is not assumed either.
test "a bound against the loop's own list read where the loop is left is not assumed" {
    marked_op = "list_append_unsafe";
    const work = try proverWork(
        \\build : List(U64), U64 -> U64
        \\build = |seed, n| {
        \\    var $acc = seed
        \\    var $i = List.len(seed)
        \\    var $sum = 0.U64
        \\    while $i < n {
        \\        $acc = List.append($acc, $i)
        \\        $i = $i + 1
        \\        last = List.get($acc, $i.minus_wrap(1)) ?? 0
        \\        $sum = $sum.plus_wrap(last)
        \\    }
        \\    $sum
        \\}
        \\
    , "build(List.map(bytes, |b| b.to_u64()), List.len(args) + 9)");
    try std.testing.expect(marked_shape.found);
    // Assuming the bound caps thirteen refreshes.
    try std.testing.expectEqual(@as(usize, 0), work.capped_refreshes);
    try std.testing.expectEqual(@as(usize, 5), work.rounds);
}

// The list starts at `start` items and only grows, so every edge into the
// loop proves its length is at least `start`. `start` is defined before the
// loop is entered: the bound is assumed, verifies, and proves the read just
// below `start` on every pass without a test where the loop is entered.
test "a bound against a length read before the loop is assumed and proves the read it bounds" {
    marked_op = "num_bitwise_xor";
    const work = try proverWork(
        \\grow : List(U64), U64 -> U64
        \\grow = |seed, n| {
        \\    start = List.len(seed)
        \\    if start == 0 {
        \\        return 0
        \\    } else {
        \\    }
        \\    var $acc = seed
        \\    var $k = 0.U64
        \\    var $sum = 0.U64
        \\    while $k < n {
        \\        $acc = List.append($acc, $k)
        \\        $sum = $sum.bitwise_xor(List.get($acc, start - 1) ?? 0)
        \\        $k = $k + 1
        \\    }
        \\    $sum
        \\}
        \\
    , "(grow(List.map(bytes, |b| b.to_u64()), List.len(args) + 9), grow([1, 2], List.len(args)))");
    try std.testing.expect(marked_shape.found);
    try std.testing.expect(work.invariants_verified > 0);
    try std.testing.expectEqual(@as(usize, 0), work.guards);
    // The loop head's test is the one `<` left: the read's bounds test folded.
    try std.testing.expectEqual(@as(usize, 1), marked_shape.is_lt);
    try std.testing.expectEqual(@as(usize, 1), marked_shape.get_unsafe);
}
