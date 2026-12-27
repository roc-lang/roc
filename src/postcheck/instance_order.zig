//! The order in which related method instances default their literals.
//!
//! Both lowerings derive a method's types from the methods its requirements
//! select, over a table of instances where one reads another
//! (design.md "Compiler-generated edges" and "Evidence the checker leaves to
//! lowering"). A literal nothing determines takes checking's default, but an
//! instance's literal can still be determined by an instance it reads, once
//! that one's own literals have their defaults.

const std = @import("std");
const collections = @import("collections");
const Allocator = std.mem.Allocator;

/// Which instance reads which: edges from a reader to what it reads.
pub const Reads = collections.CsrGroups(u32).Builder;

/// The instances whose literals default next: of each group of mutually
/// reading instances holding any, unless it reads another such group, the
/// member that comes first by `precedes`. `holds` says which instances hold
/// a literal nothing determines. Allocates in `arena`.
pub fn nextToDefault(
    arena: Allocator,
    reads: *const Reads,
    holds: []const bool,
    context: anytype,
    comptime precedes: fn (@TypeOf(context), u32, u32) bool,
) Allocator.Error![]const u32 {
    const read_by_reader = try reads.build(arena);
    const readers = try collections.CsrGroups(u32).transpose(arena, read_by_reader.starts, read_by_reader.items);
    const components = try collections.scc.compute(arena, read_by_reader.starts, read_by_reader.items, readers.starts, readers.items);
    const waits = try arena.alloc(bool, components.count());
    @memset(waits, false);
    var chosen: std.ArrayList(u32) = .empty;
    // No component reads a lower-numbered one.
    var component = components.count();
    while (component > 0) {
        component -= 1;
        const members = components.membersOf(component);
        if (!waits[component]) {
            var first: ?u32 = null;
            for (members) |member| {
                if (holds[member] and (first == null or precedes(context, member, first.?))) first = member;
            }
            if (first) |member| try chosen.append(arena, member) else continue;
        }
        for (members) |member| {
            for (readers.items[readers.starts[member]..readers.starts[member + 1]]) |reader| waits[components.component_of[reader]] = true;
        }
    }
    return chosen.items;
}

test "an instance's literal waits for those of the instances it reads" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const lower = struct {
        fn lower(_: void, a: u32, b: u32) bool {
            return a < b;
        }
    }.lower;
    // 0 reads 1; 1 and 2 read each other; 2 reads 3; 4 reads nothing.
    var reads = Reads.init(5);
    for ([_][2]u32{ .{ 0, 1 }, .{ 1, 2 }, .{ 2, 1 }, .{ 2, 3 } }) |edge| try reads.add(arena.allocator(), edge[0], edge[1]);
    const Case = struct { holds: [5]bool, chosen: []const u32 };
    const cases = [_]Case{
        .{ .holds = .{ true, true, true, true, true }, .chosen = &.{ 3, 4 } },
        .{ .holds = .{ true, true, true, false, false }, .chosen = &.{1} },
        .{ .holds = .{ true, false, false, false, false }, .chosen = &.{0} },
        .{ .holds = .{ false, false, false, false, false }, .chosen = &.{} },
    };
    for (cases) |case| {
        const chosen = try arena.allocator().dupe(u32, try nextToDefault(arena.allocator(), &reads, &case.holds, {}, lower));
        std.mem.sort(u32, chosen, {}, std.sort.asc(u32));
        try std.testing.expectEqualSlices(u32, case.chosen, chosen);
    }
}
