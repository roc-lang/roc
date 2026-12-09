//! Checking a recursive method constraint through nested transparent aliases
//! of a nominal type should cost about as much as checking it through the
//! nominal type directly: each extra alias layer adds a bounded amount of
//! checking work. Measures allocations made while checking, not time.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

/// Allocations made checking the issue's program with `depth` `Layer`
/// wrappers in `Deep`.
fn allocationsAtDepth(depth: usize) TestEnv.TestEnvError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    const w = &source.writer;
    try w.writeAll(
        \\Reach(ctx, st) :: { get : ctx -> st, over : (ctx, (st -> st) -> ctx) }
        \\
        \\Root := { value : U64 }.{
        \\    store : () -> Reach(Root, U64)
        \\    store = || { get: |root| root.value, over: |root, f| { ..root, value: f(root.value) } }
        \\}
        \\
        \\Wrap(outer, state) := { outer : outer, value : state }.{
        \\    store : () -> Reach(Wrap(outer, state), st)
        \\        where [outer.store : () -> Reach(outer, st)]
        \\    store = || {
        \\        Outer : outer
        \\        up = Outer.store()
        \\        get_outer = up.get
        \\        over_outer = up.over
        \\        { get: |wrapped| get_outer(wrapped.outer), over: |wrapped, f| { ..wrapped, outer: over_outer(wrapped.outer, f) } }
        \\    }
        \\}
        \\
        \\Layer(outer, state) : Wrap(outer, state)
        \\
        \\Recipe(ctx) := { mask : U128, read : ctx -> U64 }
        \\Signal(ctx) :: [Fixed(U64), Varies(Recipe(ctx))]
        \\
        \\
    );
    try w.writeAll("Deep : ");
    for (0..depth) |_| try w.writeAll("Layer(");
    try w.writeAll("Root");
    for (0..depth) |_| try w.writeAll(", {})");
    try w.writeAll(
        \\
        \\
        \\probe : Signal(Deep)
        \\probe = Signal.(Fixed(0))
        \\
        \\require_context : Signal(ctx) -> Str
        \\    where [ctx.store : () -> Reach(ctx, st)]
        \\require_context = |_| "ready"
        \\
        \\ready : Str
        \\ready = require_context(probe)
        \\
    );

    var counter = std.testing.FailingAllocator.init(std.testing.allocator, .{});
    var env = try TestEnv.initWithAllocator(counter.allocator(), "Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();
    return counter.allocations;
}

test "issue 13187: checking a recursive method constraint through nested aliases does not grow exponentially with depth" {
    const small = try allocationsAtDepth(4);
    const medium = try allocationsAtDepth(8);
    const large = try allocationsAtDepth(12);
    // Each step adds the same number of alias layers. Writing the nominal
    // `Wrap` directly in place of `Layer` makes the second increase about
    // twice the first; allow three times, far below the per-layer doubling
    // the alias chain must not cause.
    if (large - medium > 3 * (medium - small)) {
        std.debug.print("allocations: depth 4 {d}; depth 8 {d}; depth 12 {d}\n", .{ small, medium, large });
    }
    try std.testing.expect(large - medium <= 3 * (medium - small));
}
