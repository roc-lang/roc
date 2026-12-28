//! A struct whose committed layout is zero-sized stores no fields, so Boxy
//! constructs it with none, as static data's initializer machine and every
//! other LIR consumer reads it. Found by review of the zero-sized payload
//! fix.

const harness = @import("lower_to_lir_harness.zig");

test "boxy constructs a zero-sized variant payload in a static list without fields" {
    // The list literal is a static initializer: each `Element({}, {})`
    // builds a zero-sized payload struct from two zero-sized values.
    try harness.expectLowersToLirWithOptions(
        \\main! = |_args| {
        \\    var $acc = []
        \\    for e in [Element({}, {}), F, Element({}, {})] {
        \\        match e {
        \\            Element(a, c) => {
        \\                $acc = List.append($acc, (a, c))
        \\            }
        \\            F => {}
        \\        }
        \\    }
        \\    echo!(Str.inspect($acc))
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .boxy, .include_internal_static_data = true });
}
