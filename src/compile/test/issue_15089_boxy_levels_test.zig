//! Tests that `.boxy` compile-time evaluation of a chain of constants holding
//! functions costs each link work in proportion to what that link lowers.
//!
//! Constants the chain never reads, modules it never uses, other functions of
//! the module its functions come from, and code the functions it holds call
//! must cost the same beside a long chain as beside a short one, and a link
//! must cost the same however many links come before it. The cost is counted in
//! the build's allocations: how many it makes, which work done piece by piece
//! raises, and how many of them could hold something about everything beside
//! the chain, which a table made anew for each link raises. A list the links
//! share is reallocated as it grows, which is not counted once it is that
//! large.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");

const TestError = compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    std.mem.Allocator.Error ||
    error{ TestExpectedEqual, TestUnexpectedResult, LinkCostGrewWithWholeProgram };

/// What a build allocates.
const Cost = struct {
    requests: i64 = 0,
    /// The requests of at least `CountingAllocator.large` bytes, but not
    /// those growing a list already that large.
    large_requests: i64 = 0,

    fn minus(self: Cost, other: Cost) Cost {
        return .{ .requests = self.requests - other.requests, .large_requests = self.large_requests - other.large_requests };
    }
};

/// Counts what the build allocates. Every growth is a fresh request, so the
/// counts do not depend on whether the child allocator could grow in place. A
/// list asks to be remapped, is refused, and then requests its new memory.
const CountingAllocator = struct {
    child: std.mem.Allocator,
    large: usize,
    cost: Cost = .{},
    /// Whether the next request grows a list that is already large.
    growing_large: bool = false,

    fn allocator(self: *CountingAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = std.mem.Allocator.noResize, .remap = remap, .free = free } };
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.cost.requests += 1;
        if (len >= self.large and !self.growing_large) self.cost.large_requests += 1;
        self.growing_large = false;
        return self.child.rawAlloc(len, alignment, ret_addr);
    }

    fn remap(ctx: *anyopaque, memory: []u8, _: std.mem.Alignment, _: usize, _: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.growing_large = memory.len >= self.large;
        return null;
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

/// What a module holds beside its chain.
const Beside = struct {
    constants: usize = 0,
    modules: usize = 0,
    /// Functions the chain does not use in the module whose functions it
    /// holds.
    library_functions: usize = 0,
    /// Functions of the chain's module that a function it holds calls, each
    /// calling the next.
    called_functions: usize = 0,
};

/// What the chain's links hold.
const Links = enum {
    /// Both functions of the link before.
    held,
    /// A function made from the one before.
    made,
};

/// Build a module with a chain of `links` records of functions beside what
/// `beside` holds, check that every constant is stored, and report what the
/// build allocated, with requests of at least `large` bytes the large ones.
fn buildCost(shape: Links, links: usize, beside: Beside, large: usize) TestError!Cost {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa, "module [result]\n\n");
    for (0..beside.modules) |i| {
        try source.print(gpa, "import Other{d}\n", .{i});
        const path = try std.fmt.allocPrint(gpa, "Other{d}.roc", .{i});
        defer gpa.free(path);
        const text = try std.fmt.allocPrint(gpa, "Other{d} := [].{{\n    value : U64\n    value = {d}\n}}\n", .{ i, i });
        defer gpa.free(text);
        try tmp.dir.writeFile(io, .{ .sub_path = path, .data = text });
    }
    {
        var library: std.ArrayList(u8) = .empty;
        defer library.deinit(gpa);
        try library.appendSlice(gpa, "Library := [].{\n    adder : U64 -> (U64 -> U64)\n    adder = |n| |m| n + m\n");
        for (0..beside.library_functions) |i| {
            try library.print(gpa, "\n    other{d} : U64 -> (U64 -> U64)\n    other{d} = |n| |m| n * m + {d}\n", .{ i, i, i });
        }
        try library.appendSlice(gpa, "}\n");
        try tmp.dir.writeFile(io, .{ .sub_path = "Library.roc", .data = library.items });
    }
    try source.appendSlice(gpa, "import Library\n\n");
    for (0..beside.called_functions) |i| {
        try source.print(gpa, "called{d} : U64 -> U64\ncalled{d} = |n| called{d}(n) + {d}\n\n", .{ i, i, i + 1, i });
    }
    try source.print(gpa, "called{d} : U64 -> U64\ncalled{d} = |n| n\n\n", .{ beside.called_functions, beside.called_functions });
    switch (shape) {
        .held => {
            try source.appendSlice(gpa, "h0 = { a: Library.adder(1), b: |n| called0(n) + 2 }\n");
            for (1..links) |i| try source.print(gpa, "h{d} = {{ a: h{d}.b, b: h{d}.a }}\n", .{ i, i - 1, i - 1 });
            try source.print(gpa, "\nresult : U64\nresult = (h{d}.a)(40)\n", .{links - 1});
        },
        .made => {
            try source.appendSlice(gpa, "make : (U64 -> U64) -> (U64 -> U64)\nmake = |f| |n| f(n) + called0(0)\n\nh0 = make(Library.adder(1))\n");
            for (1..links) |i| try source.print(gpa, "h{d} = make(h{d})\n", .{ i, i - 1 });
            try source.print(gpa, "\nresult : U64\nresult = h{d}(40)\n", .{links - 1});
        },
    }
    for (0..beside.constants) |i| try source.print(gpa, "\nu{d} : U64\nu{d} = called0({d})\n", .{ i, i, i });
    try tmp.dir.writeFile(io, .{ .sub_path = "Levels.roc", .data = source.items });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Levels.roc", gpa);
    defer gpa.free(path);

    var counting = CountingAllocator{ .child = gpa, .large = large };
    var build = try compile_build.BuildEnv.init(counting.allocator(), .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .boxy);
    defer build.deinit();
    try build.build(path);
    const coord = build.coordinator.?;
    try std.testing.expect(!coord.hasUserErrors());
    const artifact = artifact: {
        var packages = coord.packages.iterator();
        while (packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*module| {
                if (std.mem.eql(u8, module.name, "Levels")) break :artifact module.checkedArtifact().?;
            }
        }
        return error.TestUnexpectedResult;
    };
    var constants: usize = 0;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .constant and root.kind != .callable_binding) continue;
        try std.testing.expect(root.payloadFor(.boxy) == .const_node);
        constants += 1;
    }
    try std.testing.expectEqual(links + 1 + beside.constants, constants);
    return counting.cost;
}

/// Require a chain's links to cost the same beside the `count` things
/// `beside` holds as beside nothing. A link that did one thing for each of
/// them, or made one table of them, would add at least one request for each
/// link, and a table holding a word for each is large. Most of what the
/// links share is large by the first links counted, so growing it is not
/// mistaken for either.
fn expectLinksIndependentOf(beside: Beside, count: usize) TestError!void {
    const short_chain = 320;
    const long_chain = 640;
    const large = count * @sizeOf(u32);
    const links = (try buildCost(.held, long_chain, .{}, large)).minus(try buildCost(.held, short_chain, .{}, large));
    const links_beside = (try buildCost(.held, long_chain, beside, large)).minus(try buildCost(.held, short_chain, beside, large));
    const added = links_beside.minus(links);
    const allowed = (long_chain - short_chain) / 4;
    if (added.requests > allowed or added.large_requests > allowed) {
        std.debug.print("{d} links cost {any} beside nothing and {any} beside {any}: at most {d} more allowed\n", .{
            long_chain - short_chain, links, links_beside, beside, allowed,
        });
        return error.LinkCostGrewWithWholeProgram;
    }
}

test "issue 15089: a link of functions costs no work for constants it does not read (boxy)" {
    try expectLinksIndependentOf(.{ .constants = 200 }, 200);
}

test "issue 15089: a link of functions costs no work for modules it does not use (boxy)" {
    try expectLinksIndependentOf(.{ .modules = 24 }, 24);
}

test "issue 15089: a link of functions costs no work for functions beside the ones it holds (boxy)" {
    try expectLinksIndependentOf(.{ .library_functions = 200 }, 200);
}

test "issue 15089: a link of functions costs no work for the code they call (boxy)" {
    try expectLinksIndependentOf(.{ .called_functions = 200 }, 200);
}

/// Require twice as many links to cost twice as much. A link that did work
/// for each link before it would cost four times as much, and so would one
/// that made a table of them, which is large from the first links counted.
fn expectLinksIndependentOfLength(shape: Links) TestError!void {
    const large = 80 * @sizeOf(u32);
    const at_80 = try buildCost(shape, 80, .{}, large);
    const at_160 = try buildCost(shape, 160, .{}, large);
    const at_320 = try buildCost(shape, 320, .{}, large);
    const first = at_160.minus(at_80);
    const second = at_320.minus(at_160);
    const slack = 40;
    if (4 * second.requests > 9 * first.requests or 4 * second.large_requests > 9 * first.large_requests + slack) {
        std.debug.print("{t} links cost {any} from 80 to 160 and {any} from 160 to 320\n", .{ shape, first, second });
        return error.LinkCostGrewWithWholeProgram;
    }
}

test "issue 15089: a link holding the functions before it costs the same at any length (boxy)" {
    try expectLinksIndependentOfLength(.held);
}

test "issue 15089: a link made from the function before it costs the same at any length (boxy)" {
    try expectLinksIndependentOfLength(.made);
}
