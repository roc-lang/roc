//! Regression test for https://github.com/roc-lang/roc/issues/13092.
//!
//! A polymorphic mutually recursive group must be expanded once, after which
//! every function that calls into it replays the group's interface summaries.
//! So the extra Monotype work that a larger group costs is paid once, and does
//! not grow with the number of functions that call into the group.
const std = @import("std");
const postcheck = @import("postcheck");
const harness = @import("lower_to_lir_harness.zig");

/// A generic recursive group `f0 -> f1 -> ... -> f0` over `S(a)`, and
/// `callers` separate functions that each call `f0` once from `main!`.
fn app(comptime callers: usize, comptime members: usize) []const u8 {
    comptime {
        var src: []const u8 = "S(a) : { inst : a, xs : List(U64), n : U64 }\n\n";
        for (0..members) |m| {
            const next = (m + 1) % members;
            src = src ++ std.fmt.comptimePrint(
                \\f{d} : S(a), U64 -> S(a)
                \\f{d} = |s, k| {{
                \\    p = s.xs.map(|x| x + {d}).len() + s.n
                \\    if k == 0 {{ ..s, n: s.n + p }} else f{d}({{ ..s, n: s.n + 1 }}, k - 1)
                \\}}
                \\
                \\
            , .{ m, m, m, next });
        }
        for (0..callers) |c| {
            src = src ++ std.fmt.comptimePrint(
                \\c{d} : S(a) -> S(a)
                \\c{d} = |s| f0(s, {d})
                \\
                \\
            , .{ c, c, c });
        }
        src = src ++ "main! = |args| {\n    s = { inst: args.len(), xs: [1, 2], n: 0 }\n";
        for (0..callers) |c| {
            src = src ++ std.fmt.comptimePrint("    echo!(c{d}(s).n.to_str())\n", .{c});
        }
        src = src ++ "    Ok({})\n}\n";
        return src;
    }
}

fn expansions(app_body: []const u8) harness.LowerToLirHarnessError!u64 {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectLowersToLirWithOptions(app_body, .{
        .monotype_only = true,
        .monotype_diagnostics_out = &diagnostics,
    });
    return diagnostics.specialization.interface_summary_expansions;
}

test "issue 13092: a generic mutually recursive group is expanded once for all its callers" {
    const few_small = try expansions(comptime app(2, 2));
    const few_large = try expansions(comptime app(2, 6));
    const many_small = try expansions(comptime app(8, 2));
    const many_large = try expansions(comptime app(8, 6));

    const group_cost_few_callers = few_large -| few_small;
    const group_cost_many_callers = many_large -| many_small;
    if (group_cost_many_callers > group_cost_few_callers) {
        std.debug.print(
            "interface summary expansions: 2 callers {d} (2 members) and {d} (6 members); 8 callers {d} (2 members) and {d} (6 members)\n",
            .{ few_small, few_large, many_small, many_large },
        );
        return error.RecursiveGroupExpandedPerCaller;
    }
}
