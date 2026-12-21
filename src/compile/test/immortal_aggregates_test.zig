//! Regression tests for zero-RC and single-immortal aggregate elision in
//! `src/lir/immortal_locals.zig`.
//!
//! Constructing a tag union variant whose payload contains no refcounted
//! fields (such as `Err(Stopped)` or `Err(OutOfBounds)` in a `Try` whose `Ok`
//! variant holds lists) or wraps a single immortal string literal (such as
//! `Err("bad")`) holds no heap-counted allocations, so optimized builds elide
//! no-op `incref`/`decref` statements on those locals after ARC.

const std = @import("std");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

const non_rc_err_app =
    \\State : { bytes : List(U8), other : List(U8), count : U64 }
    \\
    \\step : State, U64 -> Try(State, [Stopped])
    \\step = |state, n| {
    \\    if n == 0 return Err(Stopped)
    \\    if n == 1 return Ok(state)
    \\    Ok({ ..state, count: n })
    \\}
    \\
    \\advance = |state, n| {
    \\    next = step(state, n)?
    \\    first = next.bytes.get(0)?
    \\    Ok({ ..next, count: next.count + first.to_u64() })
    \\}
    \\
    \\main! = |args| {
    \\    n = U64.from_str(args.get(0) ?? "1")?
    \\    state = {
    \\        bytes: List.repeat(7.U8, args.len()),
    \\        other: List.repeat(9.U8, args.len() + 1),
    \\        count: 0,
    \\    }
    \\    match advance(state, n) {
    \\        Ok(s) => echo!("count=${s.count.to_str()}, lengths=${s.bytes.len().to_str()},${s.other.len().to_str()}\n")
    \\        Err(Stopped) => echo!("stopped\n")
    \\        Err(OutOfBounds) => echo!("empty\n")
    \\    }
    \\    Ok({})
    \\}
;

const heap_err_app =
    \\main! = |args| {
    \\    xs = List.repeat(1.U8, args.len() + 1)
    \\    res = if args.len() == 0 {
    \\        Err(Bad(xs))
    \\    } else {
    \\        Ok(args.len())
    \\    }
    \\    updated = match xs.set(0, 9.U8) {
    \\        Ok(u) => u
    \\        Err(_) => xs
    \\    }
    \\    match res {
    \\        Ok(v) => echo!("${v.to_str()}/${updated.len().to_str()}")
    \\        Err(Bad(ys)) => echo!("${ys.len().to_str()}/${updated.len().to_str()}")
    \\    }
    \\    Ok({})
    \\}
;

fn countTagUnionIncrefs(
    store: *const lir.LirStore,
    layouts: *const layout.Store,
    proc_id: lir.LIR.LirProcSpecId,
) std.mem.Allocator.Error!usize {
    const body = store.getProcSpecImmediate(proc_id).body.get() orelse return 0;
    var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, std.testing.allocator);
    defer walk.deinit();
    var count: usize = 0;
    while (try walk.next()) |stmt_id| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .incref and layouts.getLayout(store.getLocal(stmt.incref.value).layout_idx).tag == .tag_union) {
            count += 1;
        }
    }
    return count;
}

fn expectZeroTagUnionIncrefs(
    store: *const lir.LirStore,
    layouts: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    var saw_advance = false;
    var saw_step = false;
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_index)));
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const name = store.procDebugName(proc_id) orelse continue;
        if (std.mem.eql(u8, name, "advance")) {
            saw_advance = true;
            try std.testing.expectEqual(@as(usize, 0), try countTagUnionIncrefs(store, layouts, proc_id));
        } else if (std.mem.eql(u8, name, "step")) {
            saw_step = true;
            try std.testing.expectEqual(@as(usize, 0), try countTagUnionIncrefs(store, layouts, proc_id));
        }
    }
    try std.testing.expect(saw_advance);
    try std.testing.expect(saw_step);
}

fn expectHeapErrRetained(
    store: *const lir.LirStore,
    _: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    var saw_incref = false;
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_index)));
        const body = store.getProcSpecImmediate(proc_id).body.get() orelse continue;
        var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, std.testing.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            if (store.getCFStmt(stmt_id) == .incref) saw_incref = true;
        }
    }
    try std.testing.expect(saw_incref);
}

test "immortal_locals: non-RC Err variants in Try(record, Err) emit zero tag-union increfs" {
    try harness.expectLirInspectionWithOptions(
        non_rc_err_app,
        .{
            .inline_mode = .wrappers,
            .spec_constr_clone_inlining = .all_calls,
            .optimized_lir = true,
            .prove_ranges = true,
        },
        expectZeroTagUnionIncrefs,
    );
}

test "immortal_locals: non-immortal heap Err payload keeps its retain" {
    try harness.expectLirInspectionWithOptions(
        heap_err_app,
        .{
            .inline_mode = .wrappers,
            .spec_constr_clone_inlining = .all_calls,
            .optimized_lir = true,
            .prove_ranges = true,
        },
        expectHeapErrRetained,
    );
}
