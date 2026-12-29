//! Regression test for https://github.com/roc-lang/roc/issues/12905.
//!
//! Sorting one more element type with `List.sort_with` adds a few KB of code
//! to an optimized program, whether the sort is shared between element types
//! or each type gets a small copy. The test counts the LIR statements handed
//! to the backend, which are exact and independent of the target.
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// The most LIR statements one more sorted element type may add. An optimized
/// x86-64 build emits roughly 5 to 10 bytes of code per statement of a sort,
/// so this allows roughly 5 to 10 KB.
const max_statements_per_type = 1000;

const few_types = 1;
const many_types = 3;

const Elements = enum {
    /// Tuples of different sizes, so each type has its own layout.
    tuples,
    /// Records with different field names and one common layout.
    records,
};

var measured_statements: usize = 0;

fn countStatements(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    measured_statements = 0;
    for (store.getProcSpecs()) |proc| {
        var walk = try lir.BodyClone.ReachableStmts.init(store, proc.body.get() orelse continue);
        defer walk.deinit();
        while (try walk.next()) |_| measured_statements += 1;
    }
}

/// The size of an optimized program that builds a list of each of
/// `type_count` element types, sorts each list if `sorted`, and reads each
/// list's first element.
fn programStatements(elements: Elements, type_count: usize, sorted: bool) (std.Io.Writer.Error || harness.LowerToLirHarnessError)!usize {
    var app: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer app.deinit();
    const writer = &app.writer;
    try writer.writeAll(
        \\main! = |args| {
        \\    rows : List(U64)
        \\    rows = args.map(|s| s.count_utf8_bytes())
        \\    var $total = rows.len()
        \\
    );
    for (1..type_count + 1) |i| {
        switch (elements) {
            .tuples => {
                try writer.writeAll("    $total = $total + (rows.map(|x| (x");
                for (1..i + 1) |offset| try writer.print(", x + {d}", .{offset});
                try writer.writeAll("))");
                if (sorted) try writer.writeAll(".sort_with(|x, y| x.0.order_relative_to(y.0))");
                try writer.writeAll(".first().map_ok(|r| r.1) ?? 0)\n");
            },
            .records => {
                try writer.print("    $total = $total + (rows.map(|x| {{ a{d}: x, b{d}: {d} }})", .{ i, i, i });
                if (sorted) try writer.print(".sort_with(|x, y| x.a{d}.order_relative_to(y.a{d}))", .{ i, i });
                try writer.print(".first().map_ok(|r| r.b{d}) ?? 0)\n", .{i});
            },
        }
    }
    try writer.writeAll(
        \\    echo!(Str.inspect($total))
        \\    Ok({})
        \\}
    );
    try harness.runLoweredInspection(app.written(), .{
        .inline_mode = .wrappers,
        .optimized_lir = true,
        .list_in_place_map = true,
        .consume_dead_boxes = true,
        .prove_ranges = true,
        .include_internal_static_data = true,
    }, countStatements);
    return measured_statements;
}

/// Statements each further element type adds to the program.
fn statementsPerType(elements: Elements, sorted: bool) (std.Io.Writer.Error || harness.LowerToLirHarnessError)!usize {
    const few = try programStatements(elements, few_types, sorted);
    const many = try programStatements(elements, many_types, sorted);
    try std.testing.expect(many > few);
    return (many - few) / (many_types - few_types);
}

fn expectSmallSortPerType(elements: Elements) (std.Io.Writer.Error || harness.LowerToLirHarnessError)!void {
    // The same program without the sorts measures what the rest of each
    // call site's line costs.
    const unsorted = try statementsPerType(elements, false);
    const sorted = try statementsPerType(elements, true);
    const sort = sorted -| unsorted;
    if (sort > max_statements_per_type) {
        std.debug.print(
            "sorting one more element type ({t}) added {d} LIR statements, expected at most {d}\n",
            .{ elements, sort, max_statements_per_type },
        );
        return error.TestUnexpectedResult;
    }
}

test "issue 12905: sorting another tuple type adds little code" {
    try expectSmallSortPerType(.tuples);
}

test "issue 12905: sorting another record type with the same layout adds little code" {
    try expectSmallSortPerType(.records);
}
