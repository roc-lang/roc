//! An optimized `.boxy` program keeps the body of a function value only when
//! some call the program reaches can call that function value.
const std = @import("std");
const collections = @import("collections");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

/// The post-check settings `roc build --opt=size` uses.
const size_options: harness.LirLoweringOptions = .{
    .inline_mode = .none,
    .consume_dead_boxes = true,
    .prove_ranges = true,
    .optimized_lir = true,
    .specialization_strategy = .boxy,
};

const Expected = struct {
    kept: []const []const u8 = &.{},
    dropped: []const []const u8 = &.{},
};

fn expectBodies(comptime source: []const u8, comptime expected: Expected) harness.LowerToLirHarnessError!void {
    const Inspect = struct {
        fn holds(store: *const lir.LirStore, name: []const u8) bool {
            for (0..store.procSpecCount()) |index| {
                const proc_name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
                if (std.mem.eql(u8, proc_name, name)) return true;
            }
            return false;
        }

        fn run(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
            for (expected.kept) |name| {
                if (holds(store, name)) continue;
                std.debug.print("`{s}` can be called and was dropped\n", .{name});
                return error.TestUnexpectedResult;
            }
            for (expected.dropped) |name| {
                if (!holds(store, name)) continue;
                std.debug.print("no call can reach `{s}` and it was kept\n", .{name});
                return error.TestUnexpectedResult;
            }
        }
    };
    try harness.expectLirInspectionWithOptions(source, size_options, Inspect.run);
}

test "an effect closure no handler calls is dropped with what it calls" {
    try expectBodies(
        \\handlers : List((U64, { effect! : U64 => U64 } => U64))
        \\handlers = [|n, _io| n + 1, |n, _io| n * 2]
        \\
        \\effect! : U64 => U64
        \\effect! = |x| {
        \\    echo!(x.to_str())
        \\    x
        \\}
        \\
        \\fire! : U64, U64 => U64
        \\fire! = |i, n|
        \\    match handlers.get(i) {
        \\        Ok(h) => h(n, { effect!: |x| effect!(x + i) })
        \\        Err(_) => n
        \\    }
        \\
        \\main! = |args| {
        \\    if fire!(args.len(), 20) == 0 { echo!("none") }
        \\    Ok({})
        \\}
    , .{ .kept = &.{"fire!"}, .dropped = &.{"effect!"} });
}

test "of a record of effects, the ones some handler calls are kept" {
    try expectBodies(
        \\Io : { read! : U64 => U64, write! : U64 => U64, wait! : U64 => U64 }
        \\
        \\handlers : List((U64, Io => U64))
        \\handlers = [|n, io| (io.write!)(n), |n, _io| n * 2]
        \\
        \\read! : U64 => U64
        \\read! = |x| {
        \\    echo!("read ${x.to_str()}")
        \\    x
        \\}
        \\
        \\write! : U64 => U64
        \\write! = |x| {
        \\    echo!("write ${x.to_str()}")
        \\    x
        \\}
        \\
        \\wait! : U64 => U64
        \\wait! = |x| {
        \\    echo!("wait ${x.to_str()}")
        \\    x
        \\}
        \\
        \\fire! : U64, U64 => U64
        \\fire! = |i, n|
        \\    match handlers.get(i) {
        \\        Ok(h) => h(n, { read!: |x| read!(x + i), write!: |x| write!(x + i), wait!: |x| wait!(x + i) })
        \\        Err(_) => n
        \\    }
        \\
        \\main! = |args| {
        \\    if fire!(args.len(), 20) == 0 { echo!("none") }
        \\    Ok({})
        \\}
    , .{ .kept = &.{ "fire!", "write!" }, .dropped = &.{ "read!", "wait!" } });
}

test "a function value only an uncalled function value calls is dropped" {
    try expectBodies(
        \\inner! : U64 => U64
        \\inner! = |x| {
        \\    echo!(x.to_str())
        \\    x
        \\}
        \\
        \\run! : List((U64 => U64)), U64 => U64
        \\run! = |fs, n|
        \\    match fs.get(n) {
        \\        Ok(f!) => f!(n)
        \\        Err(_) => n
        \\    }
        \\
        \\pick : U64, { outer! : U64 => U64 } -> U64
        \\pick = |n, _io| n + 1
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    outer! = |x| run!([|y| inner!(y + n)], x)
        \\    if pick(n, { outer!: outer! }) == 0 { echo!("none") }
        \\    Ok({})
        \\}
    , .{ .dropped = &.{ "inner!", "run!" } });
}

test "function values called out of tags, lists, boxes, tuples and captures are kept" {
    try expectBodies(
        \\Step : [Run((U64 => U64)), Pair((U64 => U64), U64), Stop]
        \\
        \\say! : Str, U64 => U64
        \\say! = |name, x| {
        \\    echo!("${name} ${x.to_str()}")
        \\    x
        \\}
        \\
        \\tagged! : U64 => U64
        \\tagged! = |x| say!("tagged", x)
        \\
        \\paired! : U64 => U64
        \\paired! = |x| say!("paired", x)
        \\
        \\boxed! : U64 => U64
        \\boxed! = |x| say!("boxed", x)
        \\
        \\captured! : U64 => U64
        \\captured! = |x| say!("captured", x)
        \\
        \\unread! : U64 => U64
        \\unread! = |x| say!("unread", x)
        \\
        \\step! : Step, U64 => U64
        \\step! = |s, n|
        \\    match s {
        \\        Run(f!) => f!(n)
        \\        Pair(f!, k) => f!(n + k)
        \\        Stop => n
        \\    }
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    steps = [Run(|x| tagged!(x + n)), Stop, Pair(|x| paired!(x + n), 3)]
        \\    var $total = 0
        \\    for s in steps {
        \\        $total = $total + step!(s, n)
        \\    }
        \\    box = Box.box(|x| boxed!(x + n))
        \\    unboxed! = Box.unbox(box)
        \\    held! = |x| captured!(x + n)
        \\    callers = [|x| held!(x), |x| x]
        \\    called = match callers.get(n % 2) {
        \\        Ok(f!) => f!(n)
        \\        Err(_) => 0
        \\    }
        \\    unused = (|x| unread!(x + n), called)
        \\    if $total + unboxed!(n) + unused.1 == 0 { echo!("none") }
        \\    Ok({})
        \\}
    , .{ .kept = &.{ "tagged!", "paired!", "boxed!", "captured!" }, .dropped = &.{"unread!"} });
}

test "a function value read out of a recursive type is kept" {
    try expectBodies(
        \\Node := [Branch({ kids : List(Node), size : U64 }), Leaf((U64 => U64))]
        \\
        \\leaf! : U64 => U64
        \\leaf! = |x| {
        \\    echo!("leaf ${x.to_str()}")
        \\    x
        \\}
        \\
        \\visit! : Node, U64 => U64
        \\visit! = |node, n|
        \\    match node {
        \\        Branch({ kids, size }) => {
        \\            var $total = size
        \\            for kid in kids {
        \\                $total = $total + visit!(kid, n)
        \\            }
        \\            $total
        \\        }
        \\        Leaf(f!) => f!(n)
        \\    }
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    inner = Node.Branch({ kids: [Node.Leaf(|x| leaf!(x + n))], size: n })
        \\    if visit!(Node.Branch({ kids: [inner], size: 1 }), n) == 0 { echo!("none") }
        \\    Ok({})
        \\}
    , .{ .kept = &.{ "visit!", "leaf!" } });
}

test "a method only the runtime's comparison of a list calls is kept" {
    try expectBodies(
        \\close : U64, U64 -> Bool
        \\close = |a, b| a // 10 == b // 10
        \\
        \\Reading := { at : U64 }.{
        \\    is_eq : Reading, Reading -> Bool
        \\    is_eq = |a, b| close(a.at, b.at)
        \\}
        \\
        \\same = |a, b| a == b
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    first = [Reading.{ at: n }, Reading.{ at: n + 1 }]
        \\    second = [Reading.{ at: n + 2 }, Reading.{ at: n + 3 }]
        \\    echo!(if same(first, second) { "same" } else { "different" })
        \\    Ok({})
        \\}
    , .{ .kept = &.{"close"} });
}

/// `fire!` builds no dynamic record, and no slot of its frame holds one.
fn expectFireBuildsNoRecord(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    var fires: usize = 0;
    for (0..store.procSpecCount()) |index| {
        const id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
        const name = store.procDebugName(id) orelse continue;
        if (!std.mem.eql(u8, name, "fire!")) continue;
        fires += 1;
        const proc = store.getProcSpec(id);
        const frame_locals = store.getLocalSpan(proc.frame_locals);
        for (0..frame_locals.len) |at| {
            const dyn = store.localDyn(collections.GuardedList.at(frame_locals, at)) orelse continue;
            try std.testing.expect(dyn.storage != .frame);
        }
        var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
        defer pending.deinit(allocator);
        var visited: collections.DenseMapUnmanaged(lir.LIR.CFStmtId, void) = .empty;
        defer visited.deinit(allocator);
        try pending.append(allocator, proc.body.get() orelse return error.TestUnexpectedResult);
        const join_points = store.getJoinPointSpan(proc.join_points);
        for (0..join_points.len) |at| try pending.append(allocator, collections.GuardedList.at(join_points, at).body);
        while (pending.pop()) |stmt_id| {
            if ((try visited.getOrPut(allocator, stmt_id)).found_existing) continue;
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .dyn and store.stmtRow(stmt.dyn.data) == .record) return error.TestUnexpectedResult;
            try lir.BodyClone.appendSuccessors(store, &pending, stmt_id, allocator);
        }
    }
    try std.testing.expect(fires > 0);
}

test "a dropped function value's captures of unknown layout are not gathered" {
    try harness.expectLirInspectionWithOptions(
        \\handlers : List((U64, { effect! : U64 => U64 } => U64))
        \\handlers = [|n, _io| n + 1, |n, _io| n * 2]
        \\
        \\fire! = |i, n, extra|
        \\    match handlers.get(i) {
        \\        Ok(h) => h(n, { effect!: |x| {
        \\            echo!(extra.to_str())
        \\            x
        \\        } })
        \\        Err(_) => n
        \\    }
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    echo!(fire!(n % 2, 20, "abc").to_str())
        \\    echo!(fire!(n % 2, 20, n).to_str())
        \\    Ok({})
        \\}
    , size_options, expectFireBuildsNoRecord);
}
