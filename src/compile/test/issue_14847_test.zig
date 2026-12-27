//! repro for https://github.com/roc-lang/roc/issues/14847
//! Methods without annotations that each call several others share the
//! methods those calls select. Everything after checking must handle each
//! shared selection once, not once for each path of calls that leads to it.
//! Measures the memory allocated by a compile, not time.

const std = @import("std");
const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

/// Layers of two unannotated methods that each call both methods of the next
/// layer, so the number of paths doubles with every layer.
const LayeredProgram = struct {
    name: []const u8,
    /// A method of every layer but the last, `@` standing for the next layer's
    /// number, and one of the last layer.
    method: []const u8,
    last_method: []const u8,
    /// The declared type of a second name for each method: `ax0` for `a0`.
    /// Its own requirements are those of the method it names.
    alias_type: ?[]const u8 = null,
    /// Whether the use of the first layer was right.
    use: []const u8,

    fn allocatedBytes(self: LayeredProgram, strategy: base.SpecializationStrategy, depth: usize) (harness.LowerToLirHarnessError || std.Io.Writer.Error)!usize {
        var source = std.Io.Writer.Allocating.init(std.testing.allocator);
        defer source.deinit();
        const w = &source.writer;
        try w.writeAll("T := [T].{\n");
        for (0..depth) |layer| {
            for ("ab") |side| {
                try w.print("    {c}{d} = ", .{ side, layer });
                if (layer + 1 == depth) {
                    try w.writeAll(self.last_method);
                } else {
                    var parts = std.mem.splitScalar(u8, self.method, '@');
                    try w.writeAll(parts.first());
                    while (parts.next()) |part| try w.print("{d}{s}", .{ layer + 1, part });
                }
                try w.writeAll("\n");
                if (self.alias_type) |alias_type| {
                    try w.print("    {c}x{d} : {s}\n    {c}x{d} = {c}{d}\n", .{ side, layer, alias_type, side, layer, side, layer });
                }
            }
        }
        try w.print("}}\n\nmain! = |args| if {s} Ok({{}}) else Err(Exit(1))\n", .{self.use});

        var counting = std.testing.FailingAllocator.init(std.testing.allocator, .{});
        try harness.expectLowersToLirWithOptions(source.written(), .{
            .specialization_strategy = strategy,
            .allocator = counting.allocator(),
        });
        return counting.allocated_bytes;
    }
};

test "compiling layered methods allocates no more for each path through them" {
    const programs = [_]LayeredProgram{
        .{
            .name = "methods that return a number",
            .method = "|t, n| t.a@(n + 1) + t.b@(n + 2)",
            .last_method = "|_, n| n",
            .use = "T.T.a0(args.len()) > 2",
        },
        .{
            .name = "methods that require a method of their argument",
            .method = "|t, n| t.a@(n).concat(t.b@(n))",
            .last_method = "|_, n| n",
            .use = "T.T.a0(args).len() > 2",
        },
        .{
            .name = "methods whose last layer encodes their argument",
            .method = "|t, x, n| if n == 0 \"\" else t.a@(x, n - 1).concat(t.b@(x, n - 1))",
            .last_method = "|_, x, _| Json.to_str({ v: x })",
            .use = "T.T.a0(args, 1).is_empty()",
        },
        .{
            .name = "methods called by a second name with a declared type",
            .method = "|t, x, n| if n == 0 \"\" else t.ax@(x, n - 1).concat(t.bx@(x, n - 1))",
            .last_method = "|_, x, _| Json.to_str({ v: x })",
            .alias_type = "T, List(Str), U64 -> Str",
            .use = "T.T.a0(args, 1).is_empty()",
        },
    };
    for (programs) |program| {
        for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
            const bytes = [_]usize{
                try program.allocatedBytes(strategy, 5),
                try program.allocatedBytes(strategy, 10),
                try program.allocatedBytes(strategy, 15),
            };
            // Each of the last five layers makes 32 times the paths of the one
            // five above it. The methods of a layer are related to those of
            // every layer below, so their number can grow with the square of
            // the layers, and the memory a little faster.
            if (bytes[2] - bytes[1] <= 5 * (bytes[1] - bytes[0])) continue;
            std.debug.print("{s}, {t}: 5, 10 and 15 layers allocate {any} bytes\n", .{ program.name, strategy, bytes });
            return error.TestUnexpectedResult;
        }
    }
}
