//! Repro for https://github.com/roc-lang/roc/issues/13640
//!
//! A `Dict.update` callback that returns a bare number where a
//! `Try(v, [Missing])` is required, after reading the entry with `ok_or`, is a
//! type error. The compiler reports it and still lowers the program to LIR
//! under boxy specialization, where the ill-typed code crashes at runtime,
//! instead of faulting during boxy lowering.
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

test "issue 13640: ill-typed Dict.update callback using ok_or reports and lowers under boxy specialization" {
    for ([_]base.target.TargetUsize{ .u32, .u64 }) |width| {
        try harness.expectLowersToLirWithOptions(
            \\parse = |input| {
            \\    input.split_on("\n").keep_oks(I64.from_str)
            \\}
            \\main! = |_args| {
            \\    nums = parse("1\n2\n2\n3\n3\n3")
            \\    counted = nums.fold(Dict.empty(), |counts, num| {
            \\        counts.update(num, |value| {
            \\            before = value.ok_or(0)
            \\            before + 1
            \\        })
            \\    })
            \\    sorted = counted.to_list().sort_by(|item| { item.1 })
            \\    top3 = List.take_first(sorted, 3)
            \\    answer = top3.fold(1, |result, x| { result * x.0 })
            \\    echo!(answer.to_str())
            \\    Ok({})
            \\}
        , .{
            .specialization_strategy = .boxy,
            .target_usize = width,
            .allow_user_errors = true,
            .expected_report_title = "Infinite Type",
        });
    }
}

test "issue 13640: a top-level constant whose type reaches a rejected local cycle reports and lowers under boxy specialization" {
    for ([_]base.target.TargetUsize{ .u32, .u64 }) |width| {
        try harness.expectLowersToLirWithOptions(
            \\counts = Dict.empty().update(1.I64, |value| {
            \\    before = value.ok_or(0)
            \\    before + 1
            \\})
            \\main! = |_args| {
            \\    echo!("start")
            \\    echo!(counts.len().to_str())
            \\    Ok({})
            \\}
        , .{
            .specialization_strategy = .boxy,
            .target_usize = width,
            .allow_user_errors = true,
            .expected_report_title = "Infinite Type",
        });
    }
}
