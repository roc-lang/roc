//! Tests that finding Markdown links in docs takes time linear in the input's
//! length, even on a line full of nested or unclosed brackets.

const std = @import("std");

const DocModel = @import("../DocModel.zig");
const render_markdown = @import("../render_markdown.zig");

const testing = std.testing;
const Allocator = std.mem.Allocator;

const GrowthError = Allocator.Error || error{ WriteFailed, TestUnexpectedResult };

/// The shape of a line that a forward scan from every `[` would cross again
/// and again.
const Shape = enum {
    /// `[[[x](u)](u)...`: links nested inside each other's labels.
    nested_links,
    /// `[[[[...`: brackets that never close.
    unclosed_brackets,
    /// `[a]([a]([a](...`: labels whose URLs never close.
    unclosed_urls,
};

fn buildLine(gpa: Allocator, shape: Shape, count: usize) Allocator.Error![]u8 {
    var line = std.ArrayList(u8).empty;
    errdefer line.deinit(gpa);
    switch (shape) {
        .nested_links => {
            try line.appendNTimes(gpa, '[', count);
            try line.append(gpa, 'x');
            for (0..count) |_| try line.appendSlice(gpa, "](u)");
        },
        .unclosed_brackets => try line.appendNTimes(gpa, '[', count),
        .unclosed_urls => for (0..count) |_| try line.appendSlice(gpa, "[a]("),
    }
    return line.toOwnedSlice(gpa);
}

/// The smaller of the two sizes each shape is timed at; the larger is
/// `growth_factor` times this.
const base_count = 1_000;
const growth_factor = 8;
/// A linear scan takes about `growth_factor` times as long on the larger
/// input, and a quadratic one about `growth_factor` squared; this sits
/// between the two with room for timing noise.
const max_slowdown = 3 * growth_factor;

/// Fails unless `run` on a line of the given shape takes time roughly
/// proportional to the line's length.
fn expectLinearGrowth(
    shape: Shape,
    comptime run: fn (gpa: Allocator, line: []const u8) GrowthError!void,
) GrowthError!void {
    const small = try fastestRun(shape, base_count, run);
    const large = try fastestRun(shape, base_count * growth_factor, run);
    if (large > small * max_slowdown) {
        std.debug.print(
            "{t}: {d} ns for {d} repetitions but {d} ns for {d}, more than {d} times as long\n",
            .{ shape, small, base_count, large, base_count * growth_factor, max_slowdown },
        );
        return error.TestUnexpectedResult;
    }
}

/// Times `run` on a line of `count` repetitions of the shape, in thread CPU
/// time, keeping the fastest of several runs to shed scheduling noise.
fn fastestRun(
    shape: Shape,
    count: usize,
    comptime run: fn (gpa: Allocator, line: []const u8) GrowthError!void,
) GrowthError!u64 {
    const gpa = testing.allocator;
    const io = testing.io;
    const line = try buildLine(gpa, shape, count);
    defer gpa.free(line);

    var fastest: u64 = std.math.maxInt(u64);
    for (0..5) |_| {
        const start = std.Io.Clock.cpu_thread.now(io).toNanoseconds();
        try run(gpa, line);
        const elapsed: u64 = @intCast(std.Io.Clock.cpu_thread.now(io).toNanoseconds() - start);
        fastest = @min(fastest, @max(elapsed, 1));
    }
    return fastest;
}

fn declineShorthandRef(_: *const anyopaque, _: *std.Io.Writer, _: []const u8, _: usize, _: bool) (Allocator.Error || error{WriteFailed})!?usize {
    return null;
}

fn renderAsDocComment(gpa: Allocator, line: []const u8) GrowthError!void {
    var aw = std.Io.Writer.Allocating.init(gpa);
    defer aw.deinit();
    var slugger = render_markdown.Slugger.init(gpa);
    defer slugger.deinit();
    try render_markdown.renderDocComment(&aw.writer, gpa, line, "", .{
        .ctx = undefined, // declineShorthandRef needs no context
        .render = declineShorthandRef,
    }, &slugger, "thing");
}

fn titleAsPlainText(gpa: Allocator, line: []const u8) GrowthError!void {
    const article = render_markdown.Article{
        .slug = "growth",
        .title = line,
        .source_path = "growth.md",
        .markdown = "",
        .is_index = false,
    };
    gpa.free(try render_markdown.titlePlainText(gpa, &article));
}

fn resolveDocCommentRefs(gpa: Allocator, line: []const u8) GrowthError!void {
    const entries = try gpa.alloc(DocModel.DocEntry, 1);
    entries[0] = .{
        .name = try gpa.dupe(u8, "thing"),
        .kind = .value,
        .type_signature = null,
        .doc_comment = try gpa.dupe(u8, line),
        .children = try gpa.alloc(DocModel.DocEntry, 0),
        .doc_comment_start_line = 1,
    };
    const modules = try gpa.alloc(DocModel.ModuleDocs, 1);
    defer gpa.free(modules);
    modules[0] = .{
        .name = try gpa.dupe(u8, "Thing"),
        .package_name = try gpa.dupe(u8, "roc-thing"),
        .kind = .type_module,
        .module_doc = null,
        .entries = entries,
        .source_path = try gpa.dupe(u8, "/fake/roc-thing/package/Thing.roc"),
    };
    defer modules[0].deinit(gpa);
    var package_docs = DocModel.PackageDocs{ .name = "roc-thing", .modules = modules };
    try package_docs.resolveDocRefs(gpa);
}

test "rendering a doc comment finds links in time linear in its length" {
    try expectLinearGrowth(.nested_links, renderAsDocComment);
    try expectLinearGrowth(.unclosed_brackets, renderAsDocComment);
    try expectLinearGrowth(.unclosed_urls, renderAsDocComment);
}

test "a title's plain text finds links in time linear in its length" {
    try expectLinearGrowth(.nested_links, titleAsPlainText);
    try expectLinearGrowth(.unclosed_brackets, titleAsPlainText);
    try expectLinearGrowth(.unclosed_urls, titleAsPlainText);
}

test "resolving a doc comment's references finds links in time linear in its length" {
    try expectLinearGrowth(.nested_links, resolveDocCommentRefs);
    try expectLinearGrowth(.unclosed_brackets, resolveDocCommentRefs);
    try expectLinearGrowth(.unclosed_urls, resolveDocCommentRefs);
}
