//! Regression test for https://github.com/roc-lang/roc/issues/13794.
//!
//! Storing a compile-time constant must cost memory in proportion to the
//! value it stores. The constant here is a list of boxes, one heap
//! allocation per item, and the memory the compiler holds to store it must
//! grow with the list by no more than a small multiple of the stored image's
//! own growth. Each size is measured against the same list evaluated at
//! compile time but stored only as its length, so the comparison isolates
//! storing the list from building it.

const std = @import("std");
const base = @import("base");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");

const TestError = compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    std.mem.Allocator.Error ||
    error{ TestExpectedEqual, TestUnexpectedResult };

/// Tracks the peak of the bytes live through the compiler's allocator.
const PeakAllocator = struct {
    child: std.mem.Allocator,
    live: usize = 0,
    peak: usize = 0,

    fn allocator(self: *PeakAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    fn grow(self: *PeakAllocator, old_len: usize, new_len: usize) void {
        self.live = self.live - old_len + new_len;
        self.peak = @max(self.peak, self.live);
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        const result = self.child.rawAlloc(len, alignment, ret_addr) orelse return null;
        self.grow(0, len);
        return result;
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        if (!self.child.rawResize(memory, alignment, new_len, ret_addr)) return false;
        self.grow(memory.len, new_len);
        return true;
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        const result = self.child.rawRemap(memory, alignment, new_len, ret_addr) orelse return null;
        self.grow(memory.len, new_len);
        return result;
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *PeakAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
        self.live -= memory.len;
    }
};

const Stored = enum { list, length };

const Measurement = struct {
    peak_bytes: usize,
    image_bytes: usize,
};

fn measure(box_count: usize, stored: Stored, strategy: base.SpecializationStrategy) TestError!Measurement {
    var peak_allocator = PeakAllocator{ .child = std.testing.allocator };
    const gpa = peak_allocator.allocator();
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const definition = switch (stored) {
        .list => try std.fmt.allocPrint(std.testing.allocator, "boxes : List(Box(U64))\nboxes = build_boxes({d})", .{box_count}),
        .length => try std.fmt.allocPrint(std.testing.allocator, "boxes : U64\nboxes = build_boxes({d}).len()", .{box_count}),
    };
    defer std.testing.allocator.free(definition);
    const source = try std.fmt.allocPrint(std.testing.allocator,
        \\module [boxes]
        \\
        \\build_boxes : U64 -> List(Box(U64))
        \\build_boxes = |length| {{
        \\    var $boxes = []
        \\    var $index = 0
        \\    while $index < length {{
        \\        $boxes = $boxes.append(Box.box($index))
        \\        $index = $index + 1
        \\    }}
        \\    $boxes
        \\}}
        \\
        \\{s}
        \\
    , .{definition});
    defer std.testing.allocator.free(source);
    try tmp.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data = source });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", std.testing.allocator);
    defer std.testing.allocator.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Repro.roc", std.testing.allocator);
    defer std.testing.allocator.free(path);

    var build = try compile_build.BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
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

    var image_bytes: ?usize = null;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .constant) continue;
        try std.testing.expect(image_bytes == null);
        try std.testing.expect(root.payload == .const_node);
        const image = artifact.const_store.image(artifact.const_store.imageOf(root.payload.const_node) orelse return error.TestUnexpectedResult);
        const word = 8;
        switch (stored) {
            // The list's descriptor, then its items, each a pointer to its
            // box's number.
            .list => {
                try std.testing.expectEqual(@as(u64, box_count), std.mem.readInt(u64, image.bytes[word..][0..word], .little));
                const items: usize = @intCast(std.mem.readInt(u64, image.bytes[0..word], .little));
                for (0..box_count) |index| {
                    const boxed: usize = @intCast(std.mem.readInt(u64, image.bytes[items + index * word ..][0..word], .little));
                    try std.testing.expectEqual(@as(u64, index), std.mem.readInt(u64, image.bytes[boxed..][0..word], .little));
                }
            },
            .length => try std.testing.expectEqual(@as(u64, box_count), std.mem.readInt(u64, image.bytes[0..word], .little)),
        }
        image_bytes = image.bytes.len;
    }
    return .{ .peak_bytes = peak_allocator.peak, .image_bytes = image_bytes orelse return error.TestUnexpectedResult };
}

/// The compiler's peak memory to store the list, beyond what evaluating the
/// same list costs when only its length is stored.
fn storeCost(box_count: usize, strategy: base.SpecializationStrategy) TestError!struct { store_bytes: isize, image_bytes: usize } {
    const list = try measure(box_count, .list, strategy);
    const length = try measure(box_count, .length, strategy);
    return .{
        .store_bytes = @as(isize, @intCast(list.peak_bytes)) - @as(isize, @intCast(length.peak_bytes)),
        .image_bytes = list.image_bytes,
    };
}

test "issue 13794: storing a compile-time list of boxes costs memory in proportion to the list" {
    // https://github.com/roc-lang/roc/issues/13794
    // Doubling the list doubles its stored image. The memory held to store
    // it may grow by at most eight times as much as the image grows: room
    // for the image, its pointer offsets, the store's copy, and a table of
    // the allocations already stored.
    const allowed_bytes_per_image_byte = 8;
    for ([_]base.SpecializationStrategy{ .boxy, .lss }) |strategy| {
        const small = try storeCost(20_000, strategy);
        const large = try storeCost(40_000, strategy);
        const image_growth: isize = @intCast(large.image_bytes - small.image_bytes);
        const store_growth = large.store_bytes - small.store_bytes;
        const proportional = store_growth <= image_growth * allowed_bytes_per_image_byte;
        if (!proportional) std.debug.print(
            "{t}: storing 20,000/40,000 boxes held {d}/{d} more peak bytes than storing their length, " ++
                "for stored images of {d}/{d} bytes\n",
            .{ strategy, small.store_bytes, large.store_bytes, small.image_bytes, large.image_bytes },
        );
        try std.testing.expect(proportional);
    }
}
