//! Regression test for https://github.com/roc-lang/roc/issues/13722.
//!
//! A closure reads a captured `Dict` twice, once for its length and once to
//! insert into it. Under the policy `roc build --opt=speed --specialize=yes`
//! uses, the second read binds the dictionary owned, and ARC must not take a
//! field of that binding from the first read, whose unit the binding moved.
const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\main! = |args| {
    \\    d0 : Dict(U64, U64)
    \\    d0 = Dict.with_capacity(args.len())
    \\    f = if args.len() > 1 |i| d0.insert(i, d0.len()).len() else |i| i + 10
    \\    echo!(f(1).to_str())
    \\    Ok({})
    \\}
;

test "issue 13722: an owned second read of a captured dict is no field take from the first read" {
    try harness.expectLowersToLirWithOptions(app_body, .{
        .specialization_strategy = .lss,
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .list_in_place_map = true,
        .prove_ranges = true,
        .consume_dead_boxes = true,
        .optimized_lir = true,
    });
}
