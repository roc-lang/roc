//! Under `.boxy`, a procedure and its reuse variants share one type table, so
//! a function value the body adapts to its destination's type has one adapter
//! worker for all of them (design.md "Destination-Passing Results and
//! Allocation Reuse").
const std = @import("std");
const harness = @import("lower_to_lir_harness.zig");

// `wrap` returns `narrow` at a wider result row, so its body packs an adapter
// of `narrow`. The thunk `make` returns calls `wrap` in result position and
// hands it its own allocation, which demands `wrap`'s reuse variant.
const source =
    \\narrow : a -> Try(a, [Small])
    \\narrow = |x| Ok(x)
    \\
    \\wrap : a -> (a -> Try(a, [Small, Big]))
    \\wrap = |_| narrow
    \\
    \\make : a -> (() -> (a -> Try(a, [Small, Big])))
    \\make = |x| || wrap(x)
    \\
    \\main! = |args| {
    \\    count = args.len()
    \\    match make(count)()(count) {
    \\        Ok(0) => Err(Exit(1))
    \\        _ => Ok({})
    \\    }
    \\}
;

test "a reuse variant packs the same function adapter as its original" {
    try harness.expectLowersToLirWithOptions(source, .{ .specialization_strategy = .boxy });
}
