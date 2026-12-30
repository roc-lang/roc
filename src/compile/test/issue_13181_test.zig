//! Regression test for https://github.com/roc-lang/roc/issues/13181.
//!
//! Monotype must solve a generic function's body once, with its type
//! parameters open, and stamp each specialization out by substitution. A
//! specialization then instantiates each distinct type of the body once, so
//! the type graph an extra specialization costs depends on how many distinct
//! types the body has, not on how many expressions it has.
const std = @import("std");
const postcheck = @import("postcheck");
const harness = @import("lower_to_lir_harness.zig");

const few_uses = 2;
const many_uses = 4;

/// Arguments that each use `rebuild` at a different pair of concrete types.
const use_args = [many_uses][]const u8{
    "args.len(), args",
    "args, args.len()",
    "args.len(), args.len()",
    "args, args",
};

/// A generic `rebuild` whose body is `steps` statements that each build and
/// take apart an `(a, b)`, and a `main!` that calls it at `uses` different
/// pairs of concrete types. Every body has the same three distinct types (`a`,
/// `b` and `(a, b)`), and nothing in it depends on the concrete types: it has
/// no dispatch, literals, records, tags, branches or calls.
fn app(comptime uses: usize, comptime steps: usize) []const u8 {
    comptime {
        @setEvalBranchQuota(100_000);
        var src: []const u8 = "rebuild : a, b -> (a, b)\nrebuild = |a0, b0| {\n";
        for (0..steps) |step| {
            src = src ++ std.fmt.comptimePrint(
                "    (a{d}, b{d}) = (a{d}, b{d})\n",
                .{ step + 1, step + 1, step, step },
            );
        }
        src = src ++ std.fmt.comptimePrint("    (a{d}, b{d})\n}}\n\nmain! = |args| {{\n", .{ steps, steps });
        for (use_args[0..uses], 0..) |arguments, use| {
            src = src ++ std.fmt.comptimePrint("    _r{d} = rebuild({s})\n", .{ use, arguments });
        }
        return src ++ "    echo!(\"done\")\n    Ok({})\n}\n";
    }
}

fn lowerToMonotype(app_body: []const u8) harness.LowerToLirHarnessError!postcheck.Monotype.Lower.Diagnostics {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectLowersToLirWithOptions(app_body, .{
        .monotype_only = true,
        .monotype_diagnostics_out = &diagnostics,
    });
    return diagnostics;
}

/// The type graph nodes Monotype creates for the `many_uses - few_uses` extra
/// specializations of a `rebuild` with `steps` statements. Subtracting the
/// program with fewer uses leaves out the cost of solving the body once.
fn extraSpecializationNodes(comptime steps: usize) (harness.LowerToLirHarnessError || error{TestUnexpectedResult})!u64 {
    const few = try lowerToMonotype(comptime app(few_uses, steps));
    const many = try lowerToMonotype(comptime app(many_uses, steps));
    try std.testing.expect(many.specialization.template_misses > few.specialization.template_misses);
    try std.testing.expect(many.graph.nodes_created > few.graph.nodes_created);
    return many.graph.nodes_created - few.graph.nodes_created;
}

test "issue 13181: an extra specialization's type graph does not grow with the generic body's expression count" {
    const small = try extraSpecializationNodes(4);
    const large = try extraSpecializationNodes(64);

    // Sixteen times the statements over the same distinct types. The allowance
    // of twice the small body's cost leaves room for incidental nodes.
    if (large > small * 2) {
        std.debug.print(
            "{d} extra specializations created {d} type graph nodes for a 4-statement body and {d} for a 64-statement body\n",
            .{ many_uses - few_uses, small, large },
        );
        return error.GenericBodySolvedPerSpecialization;
    }
}
