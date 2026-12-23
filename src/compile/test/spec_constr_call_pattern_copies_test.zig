//! SpecConstr's call-pattern copies under each build's policy.
//!
//! `walk` matches on its `step` argument. `main!` calls it twice with the
//! constant `Up` and once with a step read from the program's arguments, so
//! the original `walk` stays for that last call. A speed build keeps a copy
//! of `walk` for the `Up` calls beside the original; a size build keeps only
//! the original, because the copy would not replace it.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\Step : [Up, Down]
    \\
    \\walk : List(I64), Step, I64, U64 -> I64
    \\walk = |items, step, acc, index|
    \\    match items.get(index) {
    \\        Ok(item) => {
    \\            next = match step {
    \\                Up => acc + item
    \\                Down => acc - item
    \\            }
    \\            walk(items, step, next, index + 1)
    \\        }
    \\        Err(_) => acc
    \\    }
    \\
    \\main! = |args| {
    \\    items = List.repeat(3.I64, args.len() + 4)
    \\    steps = args.map(|arg| if arg == "down" Down else Up)
    \\    step = match steps.first() {
    \\        Ok(first) => first
    \\        Err(_) => Up
    \\    }
    \\    up = walk(items, Up, 0, 0)
    \\    up_again = walk(items, Up, 1, 0)
    \\    chosen = walk(items, step, 0, 0)
    \\    echo!((up + up_again + chosen).to_str())
    \\    Ok({})
    \\}
;

/// How many procedures are `walk` or one of its call-pattern copies, which
/// keep its name.
fn walkProcCount(store: *const lir.LirStore) usize {
    var count: usize = 0;
    for (0..store.procSpecCount()) |index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        if (std.mem.eql(u8, name, "walk") or std.mem.endsWith(u8, name, ".walk")) count += 1;
    }
    return count;
}

fn expectWalkCopiedBesideOriginal(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    try std.testing.expectEqual(@as(usize, 2), walkProcCount(store));
}

fn expectWalkKeptOnce(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    try std.testing.expectEqual(@as(usize, 1), walkProcCount(store));
}

test "SpecConstr in a speed build copies a function for a constant argument beside the original" {
    try harness.expectLirInspectionWithOptions(app_body, .{
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .beside_original,
    }, expectWalkCopiedBesideOriginal);
}

test "SpecConstr in a size build keeps one copy of a function whose original other calls still need" {
    try harness.expectLirInspectionWithOptions(app_body, .{
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .replacing_original,
    }, expectWalkKeptOnce);
}
