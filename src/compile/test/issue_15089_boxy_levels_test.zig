//! Tests that `.boxy` compile-time evaluation of a chain of constants holding
//! functions costs each link work in proportion to what that link lowers.
//!
//! Constants the chain never reads, modules it never uses, other functions of
//! the module its functions come from, and code the functions it holds call
//! must cost the same beside a long chain as beside a short one, and a link
//! must cost the same however many links come before it. The cost is counted as
//! the bytes the build requests.

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");

const TestError = compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    std.mem.Allocator.Error ||
    error{ TestExpectedEqual, TestUnexpectedResult, LinkCostGrewWithWholeProgram };

/// Sums the bytes the build requests. Every growth is a fresh request, so the
/// count does not depend on whether the child allocator could grow in place.
const CountingAllocator = struct {
    child: std.mem.Allocator,
    requested_bytes: usize = 0,

    fn allocator(self: *CountingAllocator) std.mem.Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = std.mem.Allocator.noResize, .remap = std.mem.Allocator.noRemap, .free = free } };
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *CountingAllocator = @ptrCast(@alignCast(ctx));
        self.requested_bytes += len;
        return self.child.rawAlloc(len, alignment, ret_addr);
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
/// `beside` holds, check that every constant is stored, and report the bytes
/// the build requested.
fn buildBytes(shape: Links, links: usize, beside: Beside) TestError!usize {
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

    var counting = CountingAllocator{ .child = gpa };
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
    return counting.requested_bytes;
}

/// Require each of the `count` things `beside` holds to cost a longer chain at
/// most `allowed` bytes more for each added link.
fn expectLinksIndependentOf(beside: Beside, count: usize, allowed: usize) TestError!void {
    const short_chain = 2;
    const long_chain = 42;
    const beside_short = try buildBytes(.held, short_chain, beside) - try buildBytes(.held, short_chain, .{});
    const beside_long = try buildBytes(.held, long_chain, beside) - try buildBytes(.held, long_chain, .{});
    const added = (long_chain - short_chain) * count;
    if (beside_long > beside_short + added * allowed) {
        std.debug.print("{any} cost {d} bytes beside a chain of {d} and {d} beside a chain of {d}: {d} bytes each for each added link, allowed {d}\n", .{
            beside, beside_short, short_chain, beside_long, long_chain, (beside_long - beside_short) / added, allowed,
        });
        return error.LinkCostGrewWithWholeProgram;
    }
}

test "issue 15089: a link of functions costs no work for constants it does not read (boxy)" {
    try expectLinksIndependentOf(.{ .constants = 200 }, 200, 4);
}

test "issue 15089: a link of functions costs no work for modules it does not use (boxy)" {
    try expectLinksIndependentOf(.{ .modules = 24 }, 24, 32);
}

test "issue 15089: a link of functions costs no work for functions beside the ones it holds (boxy)" {
    try expectLinksIndependentOf(.{ .library_functions = 200 }, 200, 4);
}

test "issue 15089: a link of functions costs no work for the code they call (boxy)" {
    try expectLinksIndependentOf(.{ .called_functions = 200 }, 200, 4);
}

/// Require a chain twice as long to add at most twice the bytes.
fn expectLinksIndependentOfLength(shape: Links) TestError!void {
    const at_40 = try buildBytes(shape, 40, .{});
    const at_80 = try buildBytes(shape, 80, .{});
    const at_160 = try buildBytes(shape, 160, .{});
    const allowed = 2 * (at_80 - at_40) + (at_80 - at_40) / 4;
    if (at_160 - at_80 > allowed) {
        std.debug.print("{t} links cost {d}, {d} and {d} bytes at 40, 80 and 160: at most {d} allowed for the last 80\n", .{ shape, at_40, at_80, at_160, allowed });
        return error.LinkCostGrewWithWholeProgram;
    }
}

test "issue 15089: a link holding the functions before it costs the same at any length (boxy)" {
    try expectLinksIndependentOfLength(.held);
}

test "issue 15089: a link made from the function before it costs the same at any length (boxy)" {
    try expectLinksIndependentOfLength(.made);
}
