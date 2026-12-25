//! Generated stress programs, shared by the check-only benchmark
//! (`src/check_bench`) and the checker's growth tests
//! (`scaling_programs_growth_test.zig`).

const std = @import("std");

/// Each generator scales one shape of module with a size, so a checker cost
/// that grows faster than the program shows up as superlinear time in the
/// benchmark and as superlinear counts in the growth tests.
pub const Generator = enum {
    /// A chain of method calls, each on the previous call's still-flex result.
    chain,
    /// Method calls on many fields of one unannotated record parameter,
    /// followed by lists that unify those fields pairwise: the record's row
    /// grows with SIZE and is unified once per field.
    fanout,
    /// Method calls on many unannotated parameters, followed by lists that
    /// unify those parameters pairwise, so many pool vars at one
    /// generalization boundary resolve to the same few roots.
    params,
    /// A long body of arithmetic on unannotated number literals.
    literals,
    /// Many top-level unannotated constants built from number literals.
    constants,
    /// A recursive group of unannotated methods on one nominal type, each
    /// calling the next through method syntax on a concrete receiver: the
    /// whole group is one strongly connected component.
    methods,
    /// A tree of unannotated generic defs (#13308, from
    /// CONTRIBUTING/profiling/check_scaling.py).
    generic_defs,
    /// Many interpolations placing requirements on one receiver (#13310,
    /// from CONTRIBUTING/profiling/check_scaling.py).
    interpolation,

    pub fn write(self: Generator, w: *std.Io.Writer, n: usize) std.Io.Writer.Error!void {
        switch (self) {
            .generic_defs => {
                for (0..n) |i| {
                    const left = 2 * i + 1;
                    if (left + 1 < n) {
                        try w.print("f_{d} = |x| f_{d}(x) + f_{d}(x) + {d}\n\n", .{ i, left, left + 1, i });
                    } else if (left < n) {
                        try w.print("f_{d} = |x| f_{d}(x) * 2 + {d}\n\n", .{ i, left, i });
                    } else {
                        try w.print("f_{d} = |x| x * {d} + {d}\n\n", .{ i, i % 7 + 1, i });
                    }
                }
                try w.writeAll("main : I64 -> I64\nmain = |x| f_0(x)\n");
            },
            .interpolation => {
                try w.writeAll("greet : Str -> Str\ngreet = |name| {\n\tparts = [\n");
                for (0..n) |i| try w.print("\t\t\"line {d} for ${{name}} and some literal text\",\n", .{i});
                try w.writeAll("\t]\n\tStr.join_with(parts, \"\\n\")\n}\n");
            },
            .chain => {
                try w.writeAll("f = |x| {\n    v0 = x.step()\n");
                for (1..n) |i| try w.print("    v{d} = v{d}.step()\n", .{ i, i - 1 });
                try w.print("    v{d}\n}}\n", .{n - 1});
            },
            .fanout => {
                try w.writeAll("f = |r| {\n");
                for (0..n) |i| try w.print("    a{d} = r.f{d}.m()\n", .{ i, i });
                for (0..n) |i| try w.print("    b{d} = [r.f{d}, r.f{d}]\n", .{ i, i, (i + 1) % n });
                try w.writeAll("    (");
                for (0..n) |i| try w.print("a{d}, b{d}, ", .{ i, i });
                try w.writeAll(")\n}\n");
            },
            .params => {
                try w.writeAll("f = |");
                for (0..n) |i| try w.print("p{d}, ", .{i});
                try w.writeAll("| {\n");
                for (0..n) |i| try w.print("    a{d} = p{d}.m()\n", .{ i, i });
                for (0..n) |i| try w.print("    b{d} = [p{d}, p{d}]\n", .{ i, i, (i + 1) % n });
                try w.writeAll("    (");
                for (0..n) |i| try w.print("a{d}, b{d}, ", .{ i, i });
                try w.writeAll(")\n}\n");
            },
            .literals => {
                try w.writeAll("f = |x| {\n    v0 = x + 1\n");
                for (1..n) |i| try w.print("    v{d} = v{d} * {d} + {d}\n", .{ i, i - 1, i % 7 + 1, i });
                try w.print("    v{d}\n}}\n", .{n - 1});
            },
            .constants => {
                try w.writeAll("c0 = 1\n");
                for (1..n) |i| try w.print("c{d} = c{d} * {d} + {d}\n", .{ i, i - 1, i % 7 + 1, i });
            },
            .methods => {
                try w.writeAll("Counter := { count : U64 }.{\n");
                for (0..n) |i| {
                    try w.print(
                        "    m{d} = |c| if c.count == 0 {{ 0 }} else {{ Counter.{{ count: c.count - 1 }}.m{d}() }}\n",
                        .{ i, (i + 1) % n },
                    );
                }
                try w.writeAll("}\n\nmain = Counter.{ count: 10 }.m0()\n");
            },
        }
    }
};
