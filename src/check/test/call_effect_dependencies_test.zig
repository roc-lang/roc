//! Call effect dependencies (design.md "Checking Effects And Const Roots"): a
//! call of a function whose type it copies depends on the copy's dependencies,
//! not on the copy, and every other call depends on its callee.

const std = @import("std");
const can = @import("can");
const types = @import("types");
const TestEnv = @import("./TestEnv.zig");

const ModuleEnv = can.ModuleEnv;

/// The number of effect dependencies of the top-level function `name`.
fn effectDepCount(env: *TestEnv, name: []const u8) error{TestUnexpectedResult}!usize {
    const idents = env.module_env.getIdentStoreConst();
    for (env.module_env.store.sliceDefs(env.module_env.all_defs)) |def_idx| {
        const def = env.module_env.store.getDef(def_idx);
        const pattern = env.module_env.store.getPattern(def.pattern);
        if (pattern != .assign) continue;
        if (!std.mem.eql(u8, name, idents.getText(pattern.assign.ident))) continue;
        const func = env.module_env.types.resolveVar(ModuleEnv.varFrom(def_idx)).desc.content.unwrapFunc() orelse return error.TestUnexpectedResult;
        return func.effect_deps.len();
    }
    return error.TestUnexpectedResult;
}

test "call effect dependencies - a call of a generalized local function leaves no dependency" {
    var env = try TestEnv.init("Test",
        \\outer = |_| {
        \\    inner = |_| 1.U64
        \\    inner(0)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), try effectDepCount(&env, "outer"));
}

test "call effect dependencies - a chain of nested calls leaves no dependency" {
    var env = try TestEnv.init("Test",
        \\outer = |_| {
        \\    middle = |_| {
        \\        inner = |_| 1.U64
        \\        inner(0)
        \\    }
        \\    middle(0)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), try effectDepCount(&env, "outer"));
}

test "call effect dependencies - a call of a callback argument stays a dependency" {
    var env = try TestEnv.init("Test",
        \\apply = |f, x| f(x)
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), try effectDepCount(&env, "apply"));
}

test "issue 13299: a diagnostic preserves the effect of an instantiated callback" {
    var env = try TestEnv.init("Test",
        \\e! : U64 => U64
        \\e! = |n| n
        \\w = |f| |x| f(x)
        \\h = w(e!)
        \\g : U64 -> U64
        \\g = h
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", "U64 => U64");
}

test "call effect dependencies - a local function calling a captured callback stays a dependency" {
    var env = try TestEnv.init("Test",
        \\wrap = |f| {
        \\    inner = |x| f(x)
        \\    inner(0.U64)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), try effectDepCount(&env, "wrap"));
}

test "call effect dependencies - an unresolved method call stays a dependency" {
    var env = try TestEnv.init("Test",
        \\call_go = |x| x.go()
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), try effectDepCount(&env, "call_go"));
}

// Repro for https://github.com/roc-lang/roc/issues/14365: each level calls the
// one before it three times, and every one of those calls depends on `rec`. A
// formula that kept every call's copy would triple per level, so a few levels
// tell, and more would exhaust memory instead of failing.
test "issue 14365: call effect dependencies - a function reached by many calls is one dependency" {
    const gpa = std.testing.allocator;
    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa,
        \\rec = |value, flag| {
        \\    f0 = |x| {
        \\        _again = if flag value else rec(value, flag)
        \\        x
        \\    }
        \\
    );
    const levels = 8;
    for (1..levels + 1) |level| {
        try source.print(gpa,
            \\    f{[level]d} = |x| {{
            \\        _text = f{[below]d}("a")
            \\        _flag = f{[below]d}(flag)
            \\        f{[below]d}(x)
            \\    }}
            \\
        , .{ .level = level, .below = level - 1 });
    }
    try source.print(gpa,
        \\    f{d}(value)
        \\}}
    , .{levels});
    var env = try TestEnv.init("Test", source.items);
    defer env.deinit();
    try env.assertNoErrors();

    var functions: usize = 0;
    for (0..env.module_env.types.len()) |index| {
        const func = env.module_env.types.resolveVar(@fromBackingInt(@intCast(index))).desc.content.unwrapFunc() orelse continue;
        functions += 1;
        try std.testing.expect(func.effect_deps.len() <= 1);
    }
    try std.testing.expect(functions > levels);
}

test "call effect dependencies - repeated calls of a callback are one dependency" {
    var env = try TestEnv.init("Test",
        \\twice = |f, x| f(f(x))
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), try effectDepCount(&env, "twice"));
}

test "call effect dependencies - a dependency repeated by two calls is one dependency" {
    // Each function calls the one before it twice, so a formula that kept
    // both calls' copies would double at every level.
    const depth = 40;
    var source: std.ArrayListUnmanaged(u8) = .empty;
    defer source.deinit(std.testing.allocator);
    try source.appendSlice(std.testing.allocator, "f0 = |g, x| g(x)\n");
    for (1..depth) |level| {
        try source.print(std.testing.allocator, "f{d} = |g, x| (f{d}(g, x), f{d}(g, x)).0\n", .{ level, level - 1, level - 1 });
    }
    var env = try TestEnv.init("Test", source.items);
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), try effectDepCount(&env, "f39"));
}

test "call effect dependencies - a method two calls require is one dependency" {
    const depth = 40;
    var source: std.ArrayListUnmanaged(u8) = .empty;
    defer source.deinit(std.testing.allocator);
    try source.appendSlice(std.testing.allocator, "f0 = |x| x.go()\n");
    for (1..depth) |level| {
        try source.print(std.testing.allocator, "f{d} = |x| (f{d}(x), f{d}(x)).0\n", .{ level, level - 1, level - 1 });
    }
    var env = try TestEnv.init("Test", source.items);
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), try effectDepCount(&env, "f39"));
}

test "call effect dependencies - a call of a function of ground type leaves no dependency" {
    // Each call copies the type of the function before it, so a formula that
    // held the copies would hold twice as many functions at every level.
    const depth = 40;
    var source: std.ArrayListUnmanaged(u8) = .empty;
    defer source.deinit(std.testing.allocator);
    try source.appendSlice(std.testing.allocator, "f0 = |x| x + 1.U64\n");
    for (1..depth) |level| {
        try source.print(std.testing.allocator, "f{d} = |x| f{d}(x) + f{d}(x + 1)\n", .{ level, level - 1, level - 1 });
    }
    var env = try TestEnv.init("Test", source.items);
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 0), try effectDepCount(&env, "f39"));
}

test "call effect dependencies - a call of a ground function that calls its callback keeps an effect" {
    var env = try TestEnv.init("Test",
        \\tell! : U64 => U64
        \\tell! = |n| n
        \\apply = |f, n| if n == 0.U64 { f(n) + 1.U64 } else { f(n) }
        \\loud : U64 -> U64
        \\loud = |n| apply(tell!, n)
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Effectful Function Annotated As Pure", "loud");
}

test "call effect dependencies - a recursive function does not depend on itself" {
    var env = try TestEnv.init("Test",
        \\repeat = |g, x, n| if n == 0.U64 { g(x) } else { repeat(g, x, n - 1) }
        \\twice = |g, x, n| (repeat(g, x, n), repeat(g, x, n)).0
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 1), try effectDepCount(&env, "repeat"));
    try std.testing.expectEqual(@as(usize, 1), try effectDepCount(&env, "twice"));
}

test "call effect dependencies - functions that call each other share their other dependencies" {
    var env = try TestEnv.init("Test",
        \\even = |g, h, x, n| if n == 0.U64 { g(x) } else { odd(g, h, x, n - 1) }
        \\odd = |g, h, x, n| if n == 0.U64 { h(x) } else { even(g, h, x, n - 1) }
        \\both = |g, h, x, n| (even(g, h, x, n), odd(g, h, x, n)).0
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 2), try effectDepCount(&env, "even"));
    try std.testing.expectEqual(@as(usize, 2), try effectDepCount(&env, "odd"));
    try std.testing.expectEqual(@as(usize, 2), try effectDepCount(&env, "both"));
}

test "call effect dependencies - a call through recursive functions keeps an effect" {
    var env = try TestEnv.init("Test",
        \\even = |g, h, x, n| if n == 0.U64 { g(x) } else { odd(g, h, x, n - 1) }
        \\odd = |g, h, x, n| if n == 0.U64 { h(x) } else { even(g, h, x, n - 1) }
        \\pure : U64 -> U64
        \\pure = |n| n
        \\tell! : U64 => U64
        \\tell! = |n| n
        \\quiet : U64 -> U64
        \\quiet = |n| even(pure, pure, n, n)
        \\loud : U64 -> U64
        \\loud = |n| even(pure, tell!, n, n)
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Effectful Function Annotated As Pure", "loud");
}

test "call effect dependencies - a function its own type reaches keeps its dependency on itself" {
    var env = try TestEnv.init("Test",
        \\run = |m, x| if x == 0.U64 { m.foo(run) } else { run(m, x - 1) }
    );
    defer env.deinit();
    try env.assertNoErrors();
    try std.testing.expectEqual(@as(usize, 2), try effectDepCount(&env, "run"));
}
