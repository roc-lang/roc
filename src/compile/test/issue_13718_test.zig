//! A top-level empty list of functions with spare capacity builds its static
//! data: its initializer allocates the capacity rather than reserving it on an
//! empty list.
//! https://github.com/roc-lang/roc/issues/13718
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const app =
    \\c : List((I64 -> I64))
    \\c = List.with_capacity(7)
    \\
    \\main! = |_| {
    \\    echo!(Str.inspect(c.map(|f| f(0))))
    \\    Ok({})
    \\}
;

fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const exports = try harness.staticDataExports(lowered);
    defer harness.freeStaticDataExports(exports);
    try std.testing.expect(lowered.lir_result.static_data_values.items.len > 0);
}

test "issue 13718: a top-level List.with_capacity of functions builds its static data" {
    // Lowered as an optimized build lowers it, into the output it links.
    try harness.runLoweredInspection(app, .{ .inline_mode = .wrappers, .include_internal_static_data = true }, inspect);
}
