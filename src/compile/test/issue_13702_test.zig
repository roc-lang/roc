//! Regression tests for https://github.com/roc-lang/roc/issues/13702.
//!
//! When an out-of-line internal helper receives an unused parameter (such as a
//! refcounted field left behind after SpecConstr unboxing) or reads only a
//! strict subset of a struct parameter's fields, pre-ARC parameter/field
//! pruning drops the unused argument so earlier consuming mutations (such as
//! `List.set`) keep unique ownership and mutate in place instead of copying.

const std = @import("std");
const lir = @import("lir");
const layout = @import("layout");
const collections = @import("collections");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = collections.GuardedList;

const full_repro_app =
    \\State : { bytes : List(U8), tick : U32 }
    \\
    \\advance_tick = |state, n| {
    \\    x = state.tick.plus_wrap(n)
    \\    match x.bitwise_and(31) {
    \\        0 => x.plus_wrap(1).bitwise_xor(x.shr_wrap(1))
    \\        1 => x.plus_wrap(2).bitwise_xor(x.shr_wrap(2))
    \\        2 => x.plus_wrap(3).bitwise_xor(x.shr_wrap(3))
    \\        3 => x.plus_wrap(4).bitwise_xor(x.shr_wrap(4))
    \\        4 => x.plus_wrap(5).bitwise_xor(x.shr_wrap(5))
    \\        5 => x.plus_wrap(6).bitwise_xor(x.shr_wrap(6))
    \\        6 => x.plus_wrap(7).bitwise_xor(x.shr_wrap(7))
    \\        7 => x.plus_wrap(8).bitwise_xor(x.shr_wrap(1))
    \\        8 => x.plus_wrap(9).bitwise_xor(x.shr_wrap(2))
    \\        9 => x.plus_wrap(10).bitwise_xor(x.shr_wrap(3))
    \\        10 => x.plus_wrap(11).bitwise_xor(x.shr_wrap(4))
    \\        11 => x.plus_wrap(12).bitwise_xor(x.shr_wrap(5))
    \\        12 => x.plus_wrap(13).bitwise_xor(x.shr_wrap(6))
    \\        13 => x.plus_wrap(14).bitwise_xor(x.shr_wrap(7))
    \\        14 => x.plus_wrap(15).bitwise_xor(x.shr_wrap(1))
    \\        15 => x.plus_wrap(16).bitwise_xor(x.shr_wrap(2))
    \\        16 => x.plus_wrap(17).bitwise_xor(x.shr_wrap(3))
    \\        17 => x.plus_wrap(18).bitwise_xor(x.shr_wrap(4))
    \\        18 => x.plus_wrap(19).bitwise_xor(x.shr_wrap(5))
    \\        19 => x.plus_wrap(20).bitwise_xor(x.shr_wrap(6))
    \\        _ => x
    \\    }
    \\}
    \\
    \\run : State, U32 -> Try(State, [OutOfBounds])
    \\run = |state, n| {
    \\    if n == 0 return Ok(state)
    \\    index = n.bitwise_and(65535).to_u64()
    \\    bytes = state.bytes.set(index, n.to_u8_wrap())?
    \\    tick = advance_tick(state, n)
    \\    run({ bytes, tick }, n - 1)
    \\}
    \\
    \\main! = |args| {
    \\    n = U32.from_str(args.get(0) ?? "512")?
    \\    state = run({ bytes: List.repeat(n.to_u8_wrap(), 98304), tick: n }, n)?
    \\    byte = state.bytes.get(1)?
    \\    echo!("${byte.to_str()}/${state.tick.to_str()}")
    \\    Ok({})
    \\}
;

const minimal_repro_app =
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\advance = |s| {
    \\    x = s.tick + 1
    \\    (x |> pad |> pad |> pad |> pad |> pad) + 0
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

const used_bytes_app =
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\advance_reading_bytes = |s| {
    \\    x = s.tick + s.bytes.len()
    \\    (x |> pad |> pad |> pad |> pad |> pad) + 0
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    s = { bytes: List.repeat(n.to_u8_wrap(), 98304), tick: n }
    \\    bytes = s.bytes.set(1, 3)?
    \\    tick = advance_reading_bytes(s)
    \\    echo!("${bytes.get(1)?.to_str()}/${tick.to_str()}")
    \\    Ok({})
    \\}
;

const opaque_struct_app =
    \\State : { bytes : List(U8), tick : U64 }
    \\
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\advance_state : State -> U64
    \\advance_state = |s| {
    \\    x = s.tick + 1
    \\    (x |> pad |> pad |> pad |> pad |> pad) + 0
    \\}
    \\
    \\make_state : U64 -> State
    \\make_state = |n| {
    \\    if n > 10 {
    \\        { bytes: List.repeat(1.U8, n), tick: n }
    \\    } else {
    \\        { bytes: List.repeat(2.U8, n + 10), tick: n + 1 }
    \\    }
    \\}
    \\
    \\step : State -> Try(State, [OutOfBounds])
    \\step = |s| {
    \\    bytes = s.bytes.set(1, 3)?
    \\    tick = advance_state(s)
    \\    Ok({ bytes, tick })
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    s = make_state(n)
    \\    next = step(s)?
    \\    echo!("${next.bytes.get(1)?.to_str()}/${next.tick.to_str()}")
    \\    Ok({})
    \\}
;

fn countProcIncrefsAndListSets(
    store: *const lir.LirStore,
    proc_id: lir.LIR.LirProcSpecId,
) std.mem.Allocator.Error!struct { increfs: usize, list_sets: usize } {
    const body = store.getProcSpecImmediate(proc_id).body.get() orelse return .{ .increfs = 0, .list_sets = 0 };
    var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, std.testing.allocator);
    defer walk.deinit();
    var increfs: usize = 0;
    var list_sets: usize = 0;
    while (try walk.next()) |stmt_id| {
        switch (store.getCFStmt(stmt_id)) {
            .incref => increfs += 1,
            .assign_low_level => |ll| {
                if (ll.op == .list_set) list_sets += 1;
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            => {},
        }
    }
    return .{ .increfs = increfs, .list_sets = list_sets };
}

fn procHasRefcountedArg(
    store: *const lir.LirStore,
    layouts: *const layout.Store,
    proc_id: lir.LIR.LirProcSpecId,
) bool {
    const args = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
    for (0..GuardedList.borrowLen(args)) |i| {
        const arg = GuardedList.at(args, i);
        const l = layouts.getLayout(store.getLocal(arg).layout_idx);
        if (layouts.layoutContainsRefcounted(l)) return true;
    }
    return false;
}

fn expectFullReproFbip(
    store: *const lir.LirStore,
    layouts: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    var saw_run = false;
    var saw_advance_tick = false;
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_index)));
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const name = store.procDebugName(proc_id) orelse continue;
        if (std.mem.eql(u8, name, "advance_tick")) {
            saw_advance_tick = true;
            try std.testing.expect(!procHasRefcountedArg(store, layouts, proc_id));
        } else if (std.mem.eql(u8, name, "run")) {
            const counts = try countProcIncrefsAndListSets(store, proc_id);
            if (counts.list_sets > 0) {
                saw_run = true;
                // Only non-list-set error tag increfs (if any) could exist; check
                // specifically that no list layout incref appears in `run`.
                const body = store.getProcSpecImmediate(proc_id).body.get().?;
                var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, std.testing.allocator);
                defer walk.deinit();
                while (try walk.next()) |stmt_id| {
                    const stmt = store.getCFStmt(stmt_id);
                    if (stmt == .incref) {
                        const subj_layout = layouts.getLayout(store.getLocal(stmt.incref.value).layout_idx);
                        try std.testing.expect(subj_layout.tag != .list);
                    }
                }
            }
        }
    }
    try std.testing.expect(saw_run);
    try std.testing.expect(saw_advance_tick);
}

fn expectMinimalReproFbip(
    store: *const lir.LirStore,
    layouts: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    var saw_main = false;
    var saw_advance = false;
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_index)));
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const name = store.procDebugName(proc_id) orelse continue;
        if (std.mem.eql(u8, name, "advance")) {
            saw_advance = true;
            try std.testing.expect(!procHasRefcountedArg(store, layouts, proc_id));
        } else if (std.mem.eql(u8, name, "main!")) {
            saw_main = true;
            const counts = try countProcIncrefsAndListSets(store, proc_id);
            try std.testing.expect(counts.list_sets > 0);
            try std.testing.expectEqual(@as(usize, 0), counts.increfs);
        }
    }
    try std.testing.expect(saw_main);
    try std.testing.expect(saw_advance);
}

fn expectOpaqueStructNarrowedFbip(
    store: *const lir.LirStore,
    layouts: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    var saw_advance_state = false;
    var saw_step = false;
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_index)));
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const name = store.procDebugName(proc_id) orelse continue;
        if (std.mem.eql(u8, name, "advance_state")) {
            saw_advance_state = true;
            try std.testing.expect(!procHasRefcountedArg(store, layouts, proc_id));
        } else if (std.mem.eql(u8, name, "step")) {
            saw_step = true;
            const body = store.getProcSpecImmediate(proc_id).body.get().?;
            var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, std.testing.allocator);
            defer walk.deinit();
            var list_sets: usize = 0;
            while (try walk.next()) |stmt_id| {
                const stmt = store.getCFStmt(stmt_id);
                if (stmt == .assign_low_level and stmt.assign_low_level.op == .list_set) {
                    list_sets += 1;
                } else if (stmt == .incref) {
                    const subj_layout = layouts.getLayout(store.getLocal(stmt.incref.value).layout_idx);
                    try std.testing.expect(subj_layout.tag != .list);
                }
            }
            try std.testing.expect(list_sets > 0);
        }
    }
    try std.testing.expect(saw_advance_state);
    try std.testing.expect(saw_step);
}

fn expectUsedBytesRetained(
    store: *const lir.LirStore,
    layouts: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    var saw_advance = false;
    var saw_main_list_incref = false;
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(proc_index)));
        if (store.getProcSpecImmediate(proc_id).body == .none) continue;
        const name = store.procDebugName(proc_id) orelse continue;
        if (std.mem.eql(u8, name, "advance_reading_bytes")) {
            saw_advance = true;
            try std.testing.expect(procHasRefcountedArg(store, layouts, proc_id));
        } else if (std.mem.eql(u8, name, "main!")) {
            const body = store.getProcSpecImmediate(proc_id).body.get().?;
            var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(store, body, std.testing.allocator);
            defer walk.deinit();
            while (try walk.next()) |stmt_id| {
                const stmt = store.getCFStmt(stmt_id);
                if (stmt == .incref and layouts.getLayout(store.getLocal(stmt.incref.value).layout_idx).tag == .list) {
                    saw_main_list_incref = true;
                }
            }
        }
    }
    try std.testing.expect(saw_advance);
    try std.testing.expect(saw_main_list_incref);
}

test "issue 13702: full recursive loop drops unused list param and preserves FBIP list_set" {
    try harness.expectLirInspectionWithOptions(
        full_repro_app,
        .{
            .inline_mode = .wrappers,
            .spec_constr_clone_inlining = .all_calls,
            .optimized_lir = true,
            .prove_ranges = true,
        },
        expectFullReproFbip,
    );
}

test "issue 13702: minimal padded helper drops unused list param and preserves FBIP list_set" {
    try harness.expectLirInspectionWithOptions(
        minimal_repro_app,
        .{
            .inline_mode = .wrappers,
            .spec_constr_clone_inlining = .all_calls,
            .optimized_lir = true,
            .prove_ranges = true,
        },
        expectMinimalReproFbip,
    );
}

test "issue 13702: opaque struct helper narrows to live scalar field and preserves FBIP list_set" {
    try harness.expectLirInspectionWithOptions(
        opaque_struct_app,
        .{
            .inline_mode = .wrappers,
            .spec_constr_clone_inlining = .all_calls,
            .optimized_lir = true,
            .prove_ranges = true,
        },
        expectOpaqueStructNarrowedFbip,
    );
}

test "issue 13702: helper that reads bytes keeps list parameter and caller retain" {
    try harness.expectLirInspectionWithOptions(
        used_bytes_app,
        .{
            .inline_mode = .wrappers,
            .spec_constr_clone_inlining = .all_calls,
            .optimized_lir = true,
            .prove_ranges = true,
        },
        expectUsedBytesRetained,
    );
}
