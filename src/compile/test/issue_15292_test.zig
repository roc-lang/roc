//! Regression test for https://github.com/roc-lang/roc/issues/15292.
//!
//! ARC's ownership solver updates its borrow bindings incrementally when a
//! parameter changes mode, and debug builds require that update to equal
//! solving the bindings from scratch. A program that folds a custom iterator
//! over a list, called from one arm of an `if`, must lower under the
//! `--opt=speed` settings with the two solutions agreeing.
const harness = @import("lower_to_lir_harness.zig");

const app =
    \\main! = |args| {
    \\    n = args.len()
    \\    var $list = []
    \\    while $list.len() < n { $list = $list.append(n) }
    \\    list = $list
    \\    _ = if n == 1 { chain(list) } else { 0 }
    \\    crash "no"
    \\}
    \\
    \\chain : List(U64) -> U64
    \\chain = |all| Iter.custom((all, 0), Err(Unknown), |(list, i)| {
    \\    item = list.get(i) ? |_| NoMore
    \\    Ok((item, (list, i + 1)))
    \\}).fold(0, |a, b| a + b)
;

test "issue 15292: folding a custom iterator over a list lowers at --opt=speed with consistent ARC bindings" {
    try harness.expectLowersToLirWithOptions(app, .{
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .beside_original,
        .include_internal_static_data = true,
        .consume_dead_boxes = true,
        .list_in_place_map = true,
        .optimized_lir = true,
        .prove_ranges = true,
    });
}
