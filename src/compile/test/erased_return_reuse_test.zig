//! A closure called for the last time can hand its allocation to a procedure
//! it calls in tail position, through a variant of that procedure that takes
//! the allocation (design.md "Destination-Passing Results and Allocation
//! Reuse"). These tests require that variant exactly where the procedure's
//! result can hold a closure of the size the allocation has room for.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// Only optimized builds overwrite a dying closure's allocation.
const optimized: harness.LirLoweringOptions = .{
    .inline_mode = .wrappers,
    .optimized_lir = true,
};

/// How many procedures other than erased entrypoints take an allocation to
/// repack.
fn reuseVariantCount(store: *const lir.LirStore) usize {
    var count: usize = 0;
    for (store.getProcSpecs()) |proc| {
        if (proc.abi != .erased_callable and proc.erased_reuse_arg != .none) count += 1;
    }
    return count;
}

/// How many packs overwrite an allocation instead of making one.
fn repackCount(store: *const lir.LirStore) usize {
    var count: usize = 0;
    for (0..store.cfStmtCount()) |index| {
        const stmt = store.getCFStmt(@fromBackingInt(@intCast(index)));
        if (stmt != .assign_packed_erased_fn) continue;
        if (store.stmtRow(stmt.assign_packed_erased_fn.data).reuse != .none) count += 1;
    }
    return count;
}

fn expectNoVariant(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    try std.testing.expectEqual(@as(usize, 0), reuseVariantCount(store));
    try std.testing.expectEqual(@as(usize, 0), repackCount(store));
}

fn expectOneVariantThatRepacks(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    try std.testing.expectEqual(@as(usize, 1), reuseVariantCount(store));
    try std.testing.expectEqual(@as(usize, 1), repackCount(store));
}

test "a procedure whose closures do not fit the offered allocation gets no reuse variant" {
    // `step`'s closure holds one U64, and `rebuild`'s holds two.
    try harness.expectLirInspectionWithOptions(
        \\rebuild : U64, U64, U64 -> Box((U64 -> U64))
        \\rebuild = |a, b, k| if k > 0 rebuild(a + 1, b, k - 1) else Box.box(|x| x + a * b)
        \\
        \\step : U64 -> Box((U64 -> Box((U64 -> U64))))
        \\step = |s| Box.box(|n| rebuild(s, n, n))
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    next = (Box.unbox(step(n)))(n + 1)
        \\    if (Box.unbox(next))(2) == 0 Err(Exit(1)) else Ok({})
        \\}
    , optimized, expectNoVariant);
}

test "a procedure whose closure fits the offered allocation gets a reuse variant that repacks it" {
    // `step`'s and `rebuild`'s closures both hold two U64s.
    try harness.expectLirInspectionWithOptions(
        \\rebuild : U64, U64, U64 -> Box((U64 -> U64))
        \\rebuild = |a, b, k| if k > 0 rebuild(a + 1, b, k - 1) else Box.box(|x| x + a * b)
        \\
        \\step : U64, U64 -> Box((U64 -> Box((U64 -> U64))))
        \\step = |s, t| Box.box(|n| rebuild(s, t, n))
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    next = (Box.unbox(step(n, n + 3)))(n + 1)
        \\    if (Box.unbox(next))(2) == 0 Err(Exit(1)) else Ok({})
        \\}
    , optimized, expectOneVariantThatRepacks);
}
