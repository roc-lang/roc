//! A variant whose payloads are all zero-sized commits a zero-sized payload
//! struct, which has no fields: Boxy reads each payload as the zero-sized
//! value instead of projecting it out of that struct. Found by
//! `fuzz-canonicalize`.

const harness = @import("lower_to_lir_harness.zig");

test "boxy compile-time evaluation reads the payloads of a zero-sized variant" {
    // Each binder's extraction root reads `Element`'s payloads out of the
    // union its right-hand side evaluates to, under Boxy.
    try harness.expectLowersToLirWithOptions(
        \\Element(a, c) = if 2 > 1 Element({}, {}) else F
        \\
        \\main! = |_args| {
        \\    _ = a
        \\    _ = c
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .boxy });
}
