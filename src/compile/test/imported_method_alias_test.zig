//! Methods bound to another module's functions through alias chains.

const expectAppPathLowersToLir = @import("lower_to_lir_harness.zig").expectAppPathLowersToLir;

test "composing imported method alias chains frees every substitution it builds" {
    // The harness checks and lowers under `std.testing.allocator`, which fails
    // the test on a leak.
    try expectAppPathLowersToLir("test/echo/issue_12739_imported_method_chains.roc");
}
