//! Specialized reads of polymorphic constants whose instance checking named at
//! another type than the read's: one the read lifts into a named type, and one
//! whose row a wider specialization of the reading body includes (design.md
//! "Polymorphic Constants"). The CLI echo suite checks the same programs' output; these
//! lower them with the compiler's invariants checked.
const harness = @import("lower_to_lir_harness.zig");

test "constants are read at the nominal types their own types lift to" {
    try harness.expectAppPathLowersToLirWithOptions("test/echo/lifted_constant_instances.roc", .{ .specialization_strategy = .lss });
}

test "constants are read by method bodies specialized at a wider result row" {
    try harness.expectAppPathLowersToLirWithOptions("test/echo/widened_constant_instances.roc", .{ .specialization_strategy = .lss });
}
