//! Which modules publish their interface before their bodies are checked
//! (design.md "Publishing An Interface Early"), and that checking the groups
//! an interface needs first changes neither results nor report order.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const testing = std.testing;

fn expectPublishedEarly(expected: bool, module_name: []const u8, source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init(module_name, source);
    defer test_env.deinit();
    try testing.expectEqual(expected, test_env.published_early);
}

/// The source line each type problem starts on, in report order.
fn expectMismatchLines(expected: []const u32, source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("A", source);
    defer test_env.deinit();
    var lines: std.ArrayList(u32) = .empty;
    defer lines.deinit(testing.allocator);
    for (test_env.checker.problems.problems.items) |item| {
        const region = if (item == .type_mismatch)
            item.type_mismatch.actual_region
        else if (item == .polymorphic_recursion)
            item.polymorphic_recursion.region
        else
            return error.TestUnexpectedResult;
        const before = source[0..region.start.offset];
        try lines.append(testing.allocator, @intCast(1 + std.mem.countScalar(u8, before, '\n')));
    }
    try testing.expectEqualSlices(u32, expected, lines.items);
}

test "a module whose definitions are declared publishes before its bodies are checked" {
    try expectPublishedEarly(true, "A",
        \\A := [A].{
        \\    count : A -> U64
        \\    count = |_| helper(1)
        \\
        \\    keep : a -> a
        \\    keep = |x| x
        \\}
        \\
        \\helper = |n| n + 1.U64
    );
}

test "a rejected body the interface does not need leaves the module published early" {
    try expectPublishedEarly(true, "A",
        \\A := [A].{
        \\    count : A -> U64
        \\    count = |_| "not a number"
        \\}
    );
}

test "a rejected body the interface needs is published when checking ends" {
    try expectPublishedEarly(false, "A",
        \\A := [A].{
        \\    count : a -> U64
        \\    count = |_| "not a number"
        \\}
    );
}

test "a definition whose inferred type contains itself is published when checking ends" {
    // Checking the definition's body reports nothing: its type is rejected
    // once every body is checked.
    for ([_][]const u8{
        "pair = |n| (n + 1.U64, pair(n))",
        "record = |n| { n: n + 1.U64, rest: [record(n)] }",
        "returns_itself = |_| returns_itself",
    }) |definition| {
        const source = try std.fmt.allocPrint(testing.allocator, "A := [].{{\n    {s}\n}}", .{definition});
        defer testing.allocator.free(source);
        try expectPublishedEarly(false, "A", source);
    }
    try expectPublishedEarly(true, "A",
        \\A := [].{
        \\    pair = |n| (n + 1.U64, n)
        \\}
    );
}

test "a recursive nominal type is published before bodies are checked" {
    try expectPublishedEarly(true, "A",
        \\A := [Leaf, Node(A, List(A))].{
        \\    Tree(a) := [Empty, Branch(a, Tree(a), Tree(a))]
        \\
        \\    wrap = |a| A.Node(a, [a])
        \\
        \\    depth : Tree(a) -> U64
        \\    depth = |tree| match tree {
        \\        Empty => 0
        \\        Branch(_, left, _) => 1 + depth(left)
        \\    }
        \\}
    );
}

test "an application whose opened backing repeats a tag is published when checking ends" {
    const declaration =
        \\A := [].{
        \\    Wrap(r) := [Outer([Shared, ..r])]
        \\
    ;
    try expectPublishedEarly(false, "A", declaration ++
        \\
        \\    unwrap : Wrap([Shared, Own]) -> U64
        \\    unwrap = |_| 1
        \\}
    );
    try expectPublishedEarly(true, "A", declaration ++
        \\
        \\    unwrap : Wrap([Own]) -> U64
        \\    unwrap = |_| 1
        \\}
    );
}

test "a type that contains itself is reported by the module that declares it alone" {
    var imported = try TestEnv.init("A",
        \\A := [].{
        \\    pair = |n| (n + 1.U64, pair(n))
        \\}
    );
    defer imported.deinit();
    try testing.expect(!imported.published_early);
    try imported.assertOneTypeError("Infinite Type");

    var importer = try TestEnv.initWithImport("B",
        \\import A
        \\
        \\uses = (A.pair(1), A.pair(2), A.pair)
    , "A", &imported);
    defer importer.deinit();
    try importer.assertNoErrors();
}

test "groups checked for the interface report in dependency order" {
    try expectMismatchLines(&.{ 3, 6, 9, 12 },
        \\A := [A].{
        \\    plain : U64
        \\    plain = [1.U8]
        \\
        \\    generic : a -> U64
        \\    generic = |_| [2.U8]
        \\
        \\    also_plain : Str
        \\    also_plain = [3.U8]
        \\
        \\    also_generic : a -> U64
        \\    also_generic = |_| [4.U8]
        \\}
    );
}

test "polymorphic recursion reports in source order" {
    try expectMismatchLines(&.{ 2, 6 },
        \\depth : U64, a -> U64
        \\depth = |n, x| if n == 0 0 else 1 + depth(n - 1, [x])
        \\
        \\A := [A].{
        \\    size : U64, a -> U64
        \\    size = |n, x| if n == 0 0 else 1 + A.size(n - 1, [x])
        \\}
    );
}

test "a private edit leaves what importers depend on alone when a field has a default" {
    const source =
        \\A := [A].{
        \\    Kind := [Plain, Fancy]
        \\    Config := { size : U64, kind : Kind ?? Kind.Plain }
        \\
        \\    build : Config -> U64
        \\    build = |config| config.size
        \\}
    ;
    var original = try TestEnv.init("A", source);
    defer original.deinit();
    var edited = try TestEnv.init("A", source ++ "\n\nunused : U64\nunused = 7\n");
    defer edited.deinit();
    try original.assertNoErrors();
    try edited.assertNoErrors();
    try testing.expect(!std.mem.eql(u8, original.module_env.contentIdentityHash().?, edited.module_env.contentIdentityHash().?));
    try testing.expectEqualSlices(u8, &original.module_env.checking_dependency.digest, &edited.module_env.checking_dependency.digest);
}

test "a private annotation that names a public type leaves what importers depend on alone" {
    const source =
        \\A := [A].{
        \\    Config : { size : U64, name : Str, tags : List([Plain, Fancy(Str)]) }
        \\
        \\    build : Config, Str -> U64
        \\    build = |config, _| config.size
        \\
        \\    grow : Config -> Config
        \\    grow = |config| { ..config, size: config.size + 1 }
        \\}
    ;
    const private =
        \\size_of : A.Config, A.Config -> U64
        \\size_of = |a, b| a.size + b.size
        \\
        \\
    ;
    var original = try TestEnv.init("A", source);
    defer original.deinit();
    var edited = try TestEnv.init("A", private ++ source);
    defer edited.deinit();
    try original.assertNoErrors();
    try edited.assertNoErrors();
    try testing.expect(original.published_early and edited.published_early);
    try testing.expectEqualSlices(u8, &original.module_env.checking_dependency.digest, &edited.module_env.checking_dependency.digest);
}

test "a rejected use of a type two published definitions share leaves the other's uses alone" {
    var imported = try TestEnv.init("A",
        \\A := [A].{
        \\    Config : { size : U64, name : Str }
        \\
        \\    build : Config -> U64
        \\    build = |config| config.size
        \\
        \\    label : Config -> Str
        \\    label = |config| config.name
        \\}
    );
    defer imported.deinit();
    try imported.assertNoErrors();
    try testing.expect(imported.published_early);

    var importer = try TestEnv.initWithImport("B",
        \\import A
        \\
        \\bad = A.build({ size: "big", name: "a" })
        \\good = A.label({ size: 1, name: "a" })
        \\also_good = A.build({ size: 1, name: "a" })
    , "A", &imported);
    defer importer.deinit();
    try importer.assertOneTypeError("Type Mismatch");
}

// The string's type is decided at the end of the module, and with it the row
// `get` returns, so the match is judged then. Its pending diagnostic waits with
// the other reports of the group the interface needed.
test "a match that waits for an outer method choice is published when checking ends" {
    var test_env = try TestEnv.init("A",
        \\A := [A].{
        \\    digit : a, U64 -> U64
        \\    digit = |_, i| match str.to_utf8().get(i) {
        \\        Ok(_) => 1
        \\    }
        \\}
        \\
        \\str = "123456"
    );
    defer test_env.deinit();
    try testing.expect(!test_env.published_early);
    try test_env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "Err(_)");
}

test "a waiting match that covers its settled type reports nothing" {
    var test_env = try TestEnv.init("A",
        \\A := [A].{
        \\    digit : a, U64 -> U64
        \\    digit = |_, i| match str.to_utf8().get(i) {
        \\        Ok(_) => 1
        \\        Err(_) => 0
        \\    }
        \\}
        \\
        \\str = "123456"
    );
    defer test_env.deinit();
    try testing.expect(!test_env.published_early);
    try test_env.assertNoErrors();
    try testing.expectEqual(0, test_env.checker.problems.pending_static_exhaustiveness.items.len);
}

/// Check `source` as module `A`, which cannot publish early because its
/// definition `name` requires more than its declared type says, and then a
/// module that uses the definition.
fn expectRequirementPublished(source: []const u8, name: []const u8) TestEnv.TestEnvError!void {
    var imported = try TestEnv.init("A", source);
    defer imported.deinit();
    try imported.assertNoErrors();
    try testing.expect(!imported.published_early);
    const node = imported.methodTypeNode(name) orelse return error.TestUnexpectedResult;
    try testing.expect(imported.module_env.bindingSchemeCodecRequirementsForNode(node).len != 0);

    const use = try std.fmt.allocPrint(testing.allocator, "import A\n\nuses = (A.{s}(1), A.{s}(2))", .{ name, name });
    defer testing.allocator.free(use);
    var importer = try TestEnv.initWithImport("B", use, "A", &imported);
    defer importer.deinit();
    try importer.assertNoErrors();
}

test "a declared type that hides what a recursive group requires is published when checking ends" {
    try expectRequirementPublished(
        \\A := [].{
        \\    show = |n, v| if n == 0.U64 Json.to_str({ v: v }) else A.count(n - 1)
        \\
        \\    count : U64 -> Str
        \\    count = |n| A.show(n, 41)
        \\}
    , "count");
}

test "a declared type that hides what a private definition of its group requires is published when checking ends" {
    try expectRequirementPublished(
        \\A := [].{
        \\    count : U64 -> Str
        \\    count = |n| show(n, 41)
        \\}
        \\
        \\show = |n, v| if n == 0.U64 Json.to_str({ v: v }) else A.count(n - 1)
    , "count");
}

test "a requirement a recursion through a dispatch hides is published when checking ends" {
    // `show` names nothing that leads back to it.
    try expectRequirementPublished(
        \\A := [].{
        \\    Turn := [T].{
        \\        turn = |_t, n| A.count(n)
        \\    }
        \\
        \\    count : U64 -> Str
        \\    count = |n| show(n, 41)
        \\}
        \\
        \\show = |n, v| if n == 0.U64 Json.to_str({ v: v }) else A.Turn.T.turn(n - 1)
    , "count");
}

test "a recursive group whose definitions are all declared publishes before its bodies are checked" {
    try expectPublishedEarly(true, "A",
        \\A := [].{
        \\    even : U64 -> Bool
        \\    even = |n| if n == 0 True else A.odd(n - 1)
        \\
        \\    odd : U64 -> Bool
        \\    odd = |n| if n == 0 False else A.even(n - 1)
        \\}
    );
}

test "a module whose function body declares a type with a derived method is usable by its importers" {
    for ([_][]const u8{
        \\A := [].{
        \\    differs : U64 -> Bool
        \\    differs = |n| {
        \\        other = n + 1
        \\        Flag := [Off, On(U64)].{ is_eq : _ }
        \\        Flag.is_eq(Flag.On(n), Flag.On(other))
        \\    }
        \\}
        ,
        \\A := [].{
        \\    differs : a -> Bool where [a.is_eq : a, a -> Bool]
        \\    differs = |x| {
        \\        other = x
        \\        Holder := [Hold(a)].{ is_eq : _ }
        \\        Holder.is_eq(Holder.Hold(x), Holder.Hold(other))
        \\    }
        \\}
    }) |source| {
        var a_env = try TestEnv.init("A", source);
        defer a_env.deinit();
        try a_env.assertNoErrors();

        var b_env = try TestEnv.initWithImport("B",
            \\import A
            \\
            \\x : Bool
            \\x = A.differs(1.U64)
        , "A", &a_env);
        defer b_env.deinit();
        try b_env.assertNoErrors();
    }
}
