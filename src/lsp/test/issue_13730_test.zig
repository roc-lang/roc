//! Regression test for https://github.com/roc-lang/roc/issues/13730
//!
//! Hover shows an inferred type whose `where` clause is too long for one line
//! with each constraint on a line of its own.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const uri_util = lsp.uri;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Hover formatting specs for `where` clauses.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "issue 13730: hover wraps a long where clause one constraint per line", .run = hoverWrapsLongWhereClause },
};

const source_template =
    \\app [process_string] {{ pf: platform "{s}" }}
    \\
    \\combine = |a, b| a.plus(b).minus(a).times(b).div_trunc(a)
    \\
    \\process_string : Str -> Str
    \\process_string = |text| text
    \\
;

fn hoverWrapsLongWhereClause() integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var tmp = test_env.tmpDir(.{});
    defer tmp.cleanup();

    const source = try std.fmt.allocPrint(allocator, source_template, .{test_env.tmp_dir_platform_path});
    defer allocator.free(source);

    const file_name = "hover_where_13730.roc";
    try tmp.dir.writeFile(test_env.io, .{ .sub_path = file_name, .data = source });
    const file_path = try tmp.dir.realPathFileAlloc(test_env.io, file_name, allocator);
    defer allocator.free(file_path);
    const file_uri = try uri_util.pathToUri(allocator, file_path);
    defer allocator.free(file_uri);

    var checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
    defer checker.deinit();
    checker.cache_config.cache_dir = std.fs.path.dirname(file_path) orelse file_path;

    const publish_sets = try checker.check(file_uri, source, null, null);
    defer {
        for (publish_sets) |*set| set.deinit(allocator);
        allocator.free(publish_sets);
    }

    // Inside `combine` on line 2 (zero-based).
    const result = try checker.getTypeAtPosition(file_uri, source, 2, 3) orelse {
        std.debug.print("\nhover returned null at 2:3\n", .{});
        return error.TestUnexpectedResult;
    };
    const text = result.type_str;
    defer allocator.free(text);

    const expected =
        \\```roc
        \\c, d -> e
        \\  where [
        \\    c.plus : c, d -> f,
        \\    f.minus : f, c -> g,
        \\    g.times : g, d -> h,
        \\    h.div_trunc : h, c -> e,
        \\  ]
        \\```
    ;
    if (!std.mem.eql(u8, text, expected)) {
        std.debug.print("\nhover was:\n{s}\nexpected:\n{s}\n", .{ text, expected });
        return error.TestUnexpectedResult;
    }
}
