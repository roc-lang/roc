//! Regression test for https://github.com/roc-lang/roc/issues/15089.
//!
//! Compile-time evaluation lowers a chain of constants, each reading the one
//! before it, one dependency level at a time. Lowering a level must cost work
//! in proportion to what that level lowers, not to the size of the whole
//! program: constants the chain never reads cost the same to lower beside a
//! long chain as beside a short one. The cost is counted as the bytes
//! requested while generating LIR.

const std = @import("std");
const base = @import("base");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");

const TestError = compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    std.mem.Allocator.Error ||
    error{ TestExpectedEqual, TestUnexpectedResult };

/// Sums the bytes the compiler requests while it generates LIR. The build is
/// single-threaded, so the requesting thread's innermost frame names the stage
/// the request belongs to. Every growth is a fresh request, so the count does
/// not depend on whether the child allocator could grow in place.
const LirGenAllocator = struct {
    child: std.mem.Allocator,
    requested_bytes: usize = 0,

    fn allocator(self: *LirGenAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = std.mem.Allocator.noResize, .remap = std.mem.Allocator.noRemap, .free = free } };
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *LirGenAllocator = @ptrCast(@alignCast(ctx));
        const result = self.child.rawAlloc(len, alignment, ret_addr) orelse return null;
        const frame = base.ice_context.innermost() orelse return result;
        const stage = frame.stage orelse return result;
        if (std.mem.eql(u8, stage, "lir_gen")) self.requested_bytes += len;
        return result;
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *LirGenAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

/// Build a module with a chain of `chain_len` constants, each reading the one
/// before, and `unrelated` constants that read no other constant. Check the
/// value the chain ends in, and report the bytes LIR generation requested.
fn lirGenBytes(chain_len: usize, unrelated: usize) TestError!usize {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.print(gpa,
        \\module [c{d}]
        \\
        \\mix : I64, I64 -> I64
        \\mix = |a, b| if a > b a - b else a + b + 1
        \\
        \\c0 : I64
        \\c0 = 1
        \\
    , .{chain_len - 1});
    var expected: i64 = 1;
    for (1..chain_len) |i| {
        try source.print(gpa, "\nc{d} : I64\nc{d} = mix(c{d}, {d})\n", .{ i, i, i - 1, i });
        const b: i64 = @intCast(i);
        expected = if (expected > b) expected - b else expected + b + 1;
    }
    for (0..unrelated) |i| try source.print(gpa, "\nu{d} : I64\nu{d} = mix({d}, 1)\n", .{ i, i, i });
    try tmp.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data = source.items });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(path);

    var counting = LirGenAllocator{ .child = gpa };
    var build = try compile_build.BuildEnv.init(counting.allocator(), .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build.deinit();
    try build.build(path);
    const coord = build.coordinator.?;
    try std.testing.expect(!coord.hasUserErrors());
    const artifact = artifact: {
        var packages = coord.packages.iterator();
        while (packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*module| {
                if (std.mem.eql(u8, module.name, "Repro")) break :artifact module.checkedArtifact().?;
            }
        }
        return error.TestUnexpectedResult;
    };

    // Every constant is evaluated, and the chain's last value is among them.
    var constants: usize = 0;
    var found_last = false;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .constant) continue;
        try std.testing.expect(root.payload == .const_node);
        const image = artifact.const_store.image(artifact.const_store.imageOf(root.payload.const_node) orelse return error.TestUnexpectedResult);
        constants += 1;
        if (std.mem.readInt(i64, image.bytes[0..8], .little) == expected) found_last = true;
    }
    try std.testing.expectEqual(chain_len + unrelated, constants);
    try std.testing.expect(found_last);
    return counting.requested_bytes;
}

/// The bytes LIR generation requests for `unrelated` constants beside a chain
/// of `chain_len`, beyond what it requests for the chain alone.
fn unrelatedBytes(chain_len: usize, unrelated: usize) TestError!usize {
    const alone = try lirGenBytes(chain_len, 0);
    const beside = try lirGenBytes(chain_len, unrelated);
    try std.testing.expect(alone > 0);
    try std.testing.expect(beside > alone);
    return beside - alone;
}

test "issue 15089: lowering one level of a constant chain does not cost work for the whole program" {
    // https://github.com/roc-lang/roc/issues/15089
    // The unrelated constants all belong to one level, so lengthening the
    // chain adds levels that lower none of them. The allowance leaves room
    // for tables shared by all levels to reach their next capacity.
    const unrelated = 200;
    const short_chain = 2;
    const long_chain = 160;
    const allowed_bytes_per_constant_per_level = 16;

    const beside_short = try unrelatedBytes(short_chain, unrelated);
    const beside_long = try unrelatedBytes(long_chain, unrelated);
    const added_levels = long_chain - short_chain;
    const allowed_growth = added_levels * unrelated * allowed_bytes_per_constant_per_level;
    if (beside_long > beside_short + allowed_growth) {
        std.debug.print(
            "{d} unrelated constants cost {d} bytes of LIR generation beside a chain of {d} and {d} beside a chain of {d}: " ++
                "{d} bytes per constant for each added level, allowed {d}\n",
            .{
                unrelated,                                                 beside_short,                         short_chain, beside_long, long_chain,
                (beside_long - beside_short) / (added_levels * unrelated), allowed_bytes_per_constant_per_level,
            },
        );
        return error.LevelLoweringCostGrewWithWholeProgram;
    }
}
