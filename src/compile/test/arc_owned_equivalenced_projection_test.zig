//! A tag payload read twice from one loop value, where the dominating read
//! is borrowed and the later one is bound owned, because one branch passes
//! the whole record to a call. ARC rewrites the later read as an alias of
//! the earlier one, so it must plan that owned alias's field takes against
//! the alias's own unit, not the earlier read's: the alias moves the earlier
//! read's unit when it is bound. Inlining `Dict.insert` into the loop
//! produces this shape.
const harness = @import("lower_to_lir_harness.zig");

test "an owned alias of a dominating tag payload read takes its fields from its own unit" {
    try harness.expectLowersToLirWithOptions(
        \\bump : { d : Dict(U64, U64), n : U64 }, U64 -> { d : Dict(U64, U64), n : U64 }
        \\bump = |held, i| {
        \\    k = held.d.len()
        \\    { d: held.d.insert(i, i + k), n: held.n }
        \\}
        \\main! = |args| {
        \\    var $held = { d: Dict.with_capacity(args.len()), n: 1 }
        \\    var $i = 0
        \\    while $i < 100 {
        \\        $held = bump($held, $i)
        \\        $i = $i + 1
        \\    }
        \\    echo!("ok")
        \\    Ok({})
        \\}
    ,
        .{ .inline_mode = .wrappers, .optimized_lir = true, .list_in_place_map = true, .consume_dead_boxes = true, .prove_ranges = true },
    );
}
