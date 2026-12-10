//! Regression test for https://github.com/roc-lang/roc/issues/13806.
//!
//! Lowering a self-recursive generic function costs about the size of its
//! body, so Monotype's union-find work grows linearly with the number of
//! recursive calls in that body. Doubling the recursive calls should about
//! double the work, not multiply it by eight.
const std = @import("std");
const postcheck = @import("postcheck");
const harness = @import("lower_to_lir_harness.zig");

/// A generic function `g : Step(a) -> S(a)` whose body matches on `calls`
/// variants, each of which does a little work and then calls `g` again with
/// the next variant, plus two functions that call `g` once from `main!`.
fn app(comptime calls: usize) []const u8 {
    comptime {
        var src: []const u8 = "S(a) : { inst : a, xs : List(U64), n : U64 }\n\nStep(a) : [";
        for (0..calls) |m| {
            if (m != 0) src = src ++ ", ";
            src = src ++ std.fmt.comptimePrint("F{d}(S(a), U64)", .{m});
        }
        src = src ++ "]\n\ng : Step(a) -> S(a)\ng = |step| match step {\n";
        for (0..calls) |m| {
            const next = (m + 1) % calls;
            src = src ++ std.fmt.comptimePrint(
                \\    F{d}(s, k) => {{
                \\        p = s.xs.map(|x| x + {d}).len() + s.n
                \\        if k == 0 {{ ..s, n: s.n + p }} else g(F{d}({{ ..s, n: s.n + 1 }}, k - 1))
                \\    }}
                \\
            , .{ m, m, next });
        }
        src = src ++ "}\n\n";
        for (0..2) |c| {
            src = src ++ std.fmt.comptimePrint(
                \\c{d} : S(a) -> S(a)
                \\c{d} = |s| g(F0(s, {d}))
                \\
                \\
            , .{ c, c, c });
        }
        src = src ++ "main! = |args| {\n    s = { inst: args.len(), xs: [1, 2], n: 0 }\n";
        for (0..2) |c| {
            src = src ++ std.fmt.comptimePrint("    echo!(c{d}(s).n.to_str())\n", .{c});
        }
        src = src ++ "    Ok({})\n}\n";
        return src;
    }
}

fn unionFindResolutions(app_body: []const u8) harness.LowerToLirHarnessError!u64 {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectLowersToLirWithOptions(app_body, .{
        .monotype_only = true,
        .monotype_diagnostics_out = &diagnostics,
    });
    return diagnostics.graph.union_find_resolutions;
}

test "issue 13806: lowering a self-recursive generic function grows linearly with its recursive calls" {
    const at_four = try unionFindResolutions(comptime app(4));
    const at_eight = try unionFindResolutions(comptime app(8));
    const at_sixteen = try unionFindResolutions(comptime app(16));

    try std.testing.expect(at_eight > at_four);
    // Linear growth makes the second increase (8 -> 16 calls) about twice the
    // first (4 -> 8 calls); quadratic growth makes it four times, cubic eight.
    const first_increase = at_eight - at_four;
    const second_increase = at_sixteen -| at_eight;
    if (second_increase > first_increase * 3) {
        std.debug.print(
            "union-find resolutions: {d}, {d} and {d} at 4, 8 and 16 recursive calls\n",
            .{ at_four, at_eight, at_sixteen },
        );
        return error.RecursiveFunctionLoweringGrewSuperlinearly;
    }
}
