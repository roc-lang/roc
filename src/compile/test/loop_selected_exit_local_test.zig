//! Regression tests for how a loop hands its result to the code after it: the
//! exits write the components the continuation reads, never an aggregate that
//! is built at one side and taken apart at the other.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");
const expectLowersToLir = harness.expectLowersToLir;

test "loop exit carrying substituted local binder state lowers to LIR" {
    try expectLowersToLir(
        \\walk_closure = |s, v| {
        \\    v_num = match U64.from_str(v) { Ok(n) => n, _ => 0 }
        \\    match s {
        \\        (Unknown(Undefined), _) => Continue((Unknown(Value(v_num)), 0))
        \\        (Unknown(Value(prev)), _) =>
        \\            if v_num > prev {
        \\                Continue((Ascending(v_num), 0))
        \\            } else {
        \\                Break((Unknown(Undefined), 1))
        \\            }
        \\        (Ascending(_), _) => Break((Unknown(Undefined), 1))
        \\    }
        \\}
        \\
        \\main! = |_| {
        \\    (s, _) = List.fold_until(Str.split_on("", ""), (Unknown(Undefined), 0), walk_closure)
        \\    match s {
        \\        Unknown(_) => Ok({})
        \\        Ascending(_) => Ok({})
        \\    }
        \\}
    );
}

const ExitShape = struct {
    found: bool = false,
    increfs: usize = 0,
    structs: usize = 0,
};

var exit_shape: ExitShape = .{};
/// Text only the procedure under test contains.
var exit_shape_marker: []const u8 = "";

/// Count the retains and struct constructions in the procedure that contains
/// `exit_shape_marker`.
fn countExitShape(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    exit_shape = .{};
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, exit_shape_marker) == 0) continue;
        exit_shape = .{
            .found = true,
            .increfs = std.mem.count(u8, text, "incref "),
            .structs = std.mem.count(u8, text, "= struct(l"),
        };
        return;
    }
}

// A loop left by `break` from inside its body, with a list among its
// variables and a loop around it. Every variable the inner loop changes is
// read after it, so no component is unused, yet the exit still hands each
// over directly: built as a tuple and read back field by field, every read
// would retain and release the list inside it on each pass of the outer loop.
test "a loop left by break hands every variable its continuation reads to it directly" {
    try expectDirectExits("list_set",
        \\walk : List(U16), List(U32), U64 -> List(U32)
        \\walk = |xs0, out0, n| {
        \\    var $xs = xs0
        \\    var $out = out0
        \\    var $i = 0.U64
        \\    while $i < n {
        \\        var $found = 0.U64
        \\        while True {
        \\            v = List.get($xs, $i) ?? 0
        \\            $xs = match List.set($xs, $i.bitwise_and(63), 3) {
        \\                Ok(next) => next
        \\                Err(_) => crash "set"
        \\            }
        \\            if v == 7 {
        \\                $found = $i
        \\                break
        \\            } else {
        \\                $i = $i.plus_wrap(1)
        \\                if $i >= n {
        \\                    break
        \\                } else {
        \\                }
        \\            }
        \\        }
        \\        $out = List.append($out, $found.to_u32_wrap())
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $out
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I8), ..])
        \\main! = |args| {
        \\    out = walk(List.repeat(0.U16, 100 + args.len()), List.with_capacity(8), args.len())
        \\    echo!(Str.inspect(List.len(out)))
        \\    Ok({})
        \\}
    );
}

/// Lower `app_body` as `--opt=speed` does and require that the procedure
/// containing `marker` neither builds a struct nor retains anything.
fn expectDirectExits(marker: []const u8, app_body: []const u8) harness.LowerToLirHarnessError!void {
    try inspectExitShape(marker, app_body);
    try std.testing.expectEqual(@as(usize, 0), exit_shape.structs);
    try std.testing.expectEqual(@as(usize, 0), exit_shape.increfs);
}

/// Lower `app_body` as `--opt=speed` does and record the shape of the
/// procedure containing `marker` in `exit_shape`.
fn inspectExitShape(marker: []const u8, app_body: []const u8) harness.LowerToLirHarnessError!void {
    exit_shape_marker = marker;
    try harness.expectLirInspectionWithOptions(
        app_body,
        .{ .inline_mode = .wrappers, .prove_ranges = true },
        countExitShape,
    );
    try std.testing.expect(exit_shape.found);
}

test "a fold's tuple result with a component bound and unread is delivered by field" {
    try expectDirectExits("list_append",
        \\collect : List(U64), U64 -> List(U64)
        \\collect = |items, limit| {
        \\    (kept, _steps) = List.fold_until(items, ([], 0.U64), |(out, n), item| {
        \\        if n > limit Break((out, n)) else Continue((List.append(out, item + n), n + 1))
        \\    })
        \\    kept
        \\}
        \\
        \\main! = |args| {
        \\    out = collect(List.repeat(3, args.len()), args.len())
        \\    echo!(Str.inspect(List.len(out)))
        \\    Ok({})
        \\}
    );
}

test "a fold's tuple result with a refcounted component ignored by `_` is delivered by field" {
    try expectDirectExits("list_append",
        \\collect : List(U64), U64 -> (List(U64), U64)
        \\collect = |items, limit| {
        \\    (kept, _, steps) = List.fold_until(items, ([], "start", 0.U64), |(out, tag, n), item| {
        \\        if n > limit Break((out, "limit", n)) else Continue((List.append(out, item + n), tag, n + 1))
        \\    })
        \\    (kept, steps)
        \\}
        \\
        \\main! = |args| {
        \\    (out, steps) = collect(List.repeat(3, args.len()), args.len())
        \\    echo!(Str.inspect(List.len(out) + steps))
        \\    Ok({})
        \\}
    );
}

test "a loop exit whose tuple comes from a function is delivered by field" {
    try expectDirectExits("list_append",
        \\finish : List(U64), U64 -> (List(U64), U64, Str)
        \\finish = |xs, n| if n > 100 (xs, n, "big") else (List.append(xs, n), n + 1, "small")
        \\
        \\main! = |args| {
        \\    (xs, _, tag) = List.fold_until(List.repeat(3.U64, args.len()), ([], 0, "start"), |(acc, n, label), x| {
        \\        if n > 1000 Break(finish(acc, n)) else Continue((List.append(acc, x + n), n + 1, label))
        \\    })
        \\    echo!(Str.inspect(xs.len() + tag.count_utf8_bytes()))
        \\    Ok({})
        \\}
    );
}

// Both exits of `scan` build the same two scalars. There is no reference count
// to move, so each exit builds its own result and continues after the loop,
// rather than copying its variables to meet the other exit.
test "each exit of a loop with a scalar result continues on its own" {
    try inspectExitShape("list_get_unsafe",
        \\scan : List(U8), U64 -> U64
        \\scan = |bytes, start| {
        \\    var $i = start
        \\    var $h = 5381.U64
        \\    while True {
        \\        b = match bytes.get($i) {
        \\            Ok(v) => v
        \\            Err(_) => break
        \\        }
        \\        if b == 32 { break }
        \\        $h = $h.times_wrap(33).plus_wrap(b.to_u64())
        \\        $i = $i.plus_wrap(1)
        \\    }
        \\    $h.bitwise_xor($i)
        \\}
        \\
        \\main! = |args| {
        \\    echo!(Str.inspect(scan(List.repeat(97, args.len()), args.len())))
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(@as(usize, 2), exit_shape.structs);
    try std.testing.expectEqual(@as(usize, 0), exit_shape.increfs);
}

test "a fused stream left by break delivers its loop's variables by field" {
    try expectDirectExits("list_append",
        \\main! = |args| {
        \\    var $out = List.with_capacity(8)
        \\    var $last = 0.U64
        \\    stream = args.iter().map(|arg| arg.count_utf8_bytes()).stream().map(|n| n + 1)
        \\    for! n in stream {
        \\        if n > 100 { break }
        \\        $out = List.append($out, n)
        \\        $last = n
        \\    }
        \\    echo!(Str.inspect(List.len($out) + $last))
        \\    Ok({})
        \\}
    );
}

test "recursion threading a record becomes a loop that carries the record by field" {
    try expectDirectExits("list_append",
        \\step : { xs : List(U64), i : U64, name : Str }, U64 -> { xs : List(U64), i : U64, name : Str }
        \\step = |st, n| if st.i >= n st else step({ ..st, xs: List.append(st.xs, st.i), i: st.i + 1 }, n)
        \\
        \\main! = |args| {
        \\    var $total = 0.U64
        \\    var $k = 0.U64
        \\    while $k < 3 {
        \\        result = step({ xs: [], i: 0, name: "a" }, args.len())
        \\        $total = $total + result.xs.len()
        \\        $k = $k + 1
        \\    }
        \\    echo!(Str.inspect($total))
        \\    Ok({})
        \\}
    );
}
