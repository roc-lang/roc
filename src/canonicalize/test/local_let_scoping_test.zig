//! Tests for sequential scoping of local `let` definitions inside a block.
//!
//! Local definitions are evaluated in order: a definition is in scope only
//! after itself (self-reference) and after earlier definitions (backward
//! reference). Forward references and mutual recursion between local
//! definitions are NOT allowed and are reported with dedicated diagnostics.

const std = @import("std");
const TestEnv = @import("TestEnv.zig").TestEnv;

const testing = std.testing;

const ScopingTestError = std.mem.Allocator.Error || error{
    TestExpectedEqual,
};

const Counts = struct {
    forward_ref: usize = 0,
    mutual: usize = 0,
};

fn scopingDiagnosticCounts(source: []const u8) ScopingTestError!Counts {
    var test_env = try TestEnv.init(source);
    defer test_env.deinit();

    _ = try test_env.canonicalizeExpr();

    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);

    var counts = Counts{};
    for (diagnostics) |diag| {
        if (diag == .local_reference_before_definition) counts.forward_ref += 1;
        if (diag == .mutually_recursive_local_definitions) counts.mutual += 1;
    }
    return counts;
}

test "nested self-recursion is allowed" {
    const counts = try scopingDiagnosticCounts(
        \\|_| {
        \\    outer = |o| {
        \\        inner = |x| if (x <= 1) 1 else inner(x - 1)
        \\        inner(o)
        \\    }
        \\    outer(5)
        \\}
    );
    try testing.expectEqual(@as(usize, 0), counts.forward_ref);
    try testing.expectEqual(@as(usize, 0), counts.mutual);
}

test "block inventory: duplicate names share the latest forward-reference slot" {
    // The first b's body reads a, even though the forward marker is on the
    // last b. Looking up either declaration by statement identity loses the
    // mutual-recursion diagnostic and reports a plain forward reference.
    const counts = try scopingDiagnosticCounts(
        \\|n| {
        \\    a = |p| b(p)
        \\    b = |q| a(q)
        \\    b = |q| q
        \\    b(n)
        \\}
    );
    try testing.expectEqual(@as(usize, 1), counts.mutual);
    try testing.expectEqual(@as(usize, 0), counts.forward_ref);
}

test "block inventory: leaving a nested block restores the outer declaration" {
    const counts = try scopingDiagnosticCounts(
        \\|n| {
        \\    nested = |v| {
        \\        inner = |w| b(w)
        \\        b = |w| inner(w)
        \\        b(v)
        \\    }
        \\    outer = |w| b(w)
        \\    b = |w| outer(w)
        \\    b(nested(n))
        \\}
    );
    try testing.expectEqual(@as(usize, 2), counts.mutual);
    try testing.expectEqual(@as(usize, 0), counts.forward_ref);
}

test "block inventory: nested capture ranges preserve first-use order and exclude local functions" {
    var env = try TestEnv.init(
        \\|left, right| {
        \\    local = |n| n
        \\    || {
        \\        first = right
        \\        second = {
        \\            both = right + left
        \\            both
        \\        }
        \\        first + second + left + local(1)
        \\    }
        \\}
    );
    defer env.deinit();
    const outer = (try env.canonicalizeExpr()).?;
    const diagnostics = try env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    try testing.expectEqual(@as(usize, 0), diagnostics.len);
    const lambda = env.getCanonicalExpr(outer.idx).e_lambda;
    const block = env.getCanonicalExpr(lambda.body).e_block;
    const closure = env.getCanonicalExpr(block.final_expr).e_closure;
    const captures = env.module_env.store.sliceCaptures(closure.captures);
    const expected = [_][]const u8{ "right", "left" };
    try testing.expectEqual(expected.len, captures.len);
    for (expected, captures) |name, capture| {
        try testing.expectEqualStrings(name, env.module_env.getIdent(env.module_env.store.getCapture(capture).name));
    }
}

test "issue 13165: a match branch cannot read its enclosing unfinished binding" {
    // https://github.com/roc-lang/roc/issues/13165
    var test_env = try TestEnv.init(
        \\|take_early| {
        \\    (val, _state) = match take_early {
        \\        True => return val
        \\        False => (123, Unchanged)
        \\    }
        \\    val
        \\}
    );
    defer test_env.deinit();
    _ = try test_env.canonicalizeExpr();

    const diagnostics = try test_env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    var self_references: usize = 0;
    for (diagnostics) |diag| {
        if (diag == .self_referential_definition) self_references += 1;
    }
    try testing.expectEqual(@as(usize, 1), self_references);
}

test "singleton initializer contexts need no membership index" {
    var env = try TestEnv.init(
        \\|input| {
        \\    first = input + 1
        \\    second = first + 1
        \\    second
        \\}
    );
    defer env.deinit();
    _ = try env.canonicalizeExpr();
    const diagnostics = try env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    try testing.expectEqual(@as(usize, 0), diagnostics.len);
    try testing.expectEqual(@as(u32, 0), env.can.defining_bound_positions.capacity());
}

test "unfinished bindings survive eager blocks guards loops and nested initializers" {
    const sources = [_][]const u8{
        \\|take_early| {
        \\    (val, _state) = if take_early { return val } else { (123, Unchanged) }
        \\    val
        \\}
        ,
        \\|input| {
        \\    val = match input {
        \\        n if val == n => 1
        \\        _ => 2
        \\    }
        \\    val
        \\}
        ,
        \\|input| {
        \\    val = {
        \\        inner = val
        \\        inner + input
        \\    }
        \\    val
        \\}
        ,
        \\|input| {
        \\    val = {
        \\        for item in [input] {
        \\            return val + item
        \\        }
        \\        0
        \\    }
        \\    val
        \\}
        ,
        \\|input| {
        \\    val = {
        \\        while input {
        \\            return val
        \\        }
        \\        0
        \\    }
        \\    val
        \\}
        ,
    };
    for (sources) |source| {
        var env = try TestEnv.init(source);
        defer env.deinit();
        _ = try env.canonicalizeExpr();
        const diagnostics = try env.getDiagnostics();
        defer testing.allocator.free(diagnostics);
        var count: usize = 0;
        for (diagnostics) |diagnostic| {
            if (diagnostic == .self_referential_definition) count += 1;
        }
        try testing.expectEqual(@as(usize, 1), count);
        try testing.expectEqual(@as(u32, 0), env.can.defining_bound_positions.count());
    }
}

test "unfinished binding contexts restore after lambdas without rejecting old var values" {
    const sources = [_][]const u8{
        \\|input| {
        \\    var $val = input
        \\    ($val, other) = ($val + 1, 2)
        \\    $val + other
        \\}
        ,
        \\|input| {
        \\    recurse = |n| if n == 0 0 else recurse(n - 1)
        \\    recurse(input)
        \\}
        ,
    };
    for (sources) |source| {
        var env = try TestEnv.init(source);
        defer env.deinit();
        _ = try env.canonicalizeExpr();
        const diagnostics = try env.getDiagnostics();
        defer testing.allocator.free(diagnostics);
        for (diagnostics) |diagnostic| {
            std.debug.print("Unexpected {s} in:\n{s}\n", .{ @tagName(diagnostic), source });
        }
        try testing.expectEqual(@as(usize, 0), diagnostics.len);
        try testing.expectEqual(@as(u32, 0), env.can.defining_bound_positions.count());
    }

    var env = try TestEnv.init(
        \\|input| {
        \\    val = {
        \\        read_later = || val
        \\        _unused = read_later
        \\        val + input
        \\    }
        \\    val
        \\}
    );
    defer env.deinit();
    _ = try env.canonicalizeExpr();
    const diagnostics = try env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    var count: usize = 0;
    for (diagnostics) |diagnostic| {
        if (diagnostic == .self_referential_definition) count += 1;
    }
    try testing.expectEqual(@as(usize, 1), count);
    try testing.expectEqual(@as(usize, 1), rejectedRecursiveValues(&env));
}

/// The number of references `source` rejects as recursive values, which
/// checking reports. Canonicalizing must report nothing itself and leave no
/// definition in progress.
fn recursiveValueCount(source: []const u8) ScopingTestError!usize {
    var env = try TestEnv.init(source);
    defer env.deinit();
    _ = try env.canonicalizeExpr();
    const diagnostics = try env.getDiagnostics();
    defer testing.allocator.free(diagnostics);
    for (diagnostics) |diagnostic| std.debug.print("Unexpected {s} in:\n{s}\n", .{ @tagName(diagnostic), source });
    try testing.expectEqual(@as(usize, 0), diagnostics.len);
    try testing.expectEqual(@as(u32, 0), env.can.defining_bound_positions.count());
    return rejectedRecursiveValues(&env);
}

fn rejectedRecursiveValues(env: *const TestEnv) usize {
    const nodes = &env.module_env.store.nodes;
    var count: usize = 0;
    for (0..nodes.len()) |raw| {
        if (nodes.get(@fromBackingInt(@intCast(raw))).tag == .diag_recursive_value) count += 1;
    }
    return count;
}

test "recursive value: a function inside a local value's definition refers to the value" {
    const Case = struct { source: []const u8, cycles: usize };
    const cases = [_]Case{
        // A record holding the function.
        .{ .cycles = 1, .source =
        \\|_| {
        \\    thing = { call: |{}| thing }
        \\    thing
        \\}
        },
        // A call given the function.
        .{ .cycles = 1, .source =
        \\|same| {
        \\    count = same(|n| if n == 0 0 else count(n - 1))
        \\    count
        \\}
        },
        // Every binder of a destructured definition.
        .{ .cycles = 2, .source =
        \\|_| {
        \\    { even, odd } = { even: |x| odd(x), odd: |x| even(x) }
        \\    (even, odd)
        \\}
        },
        // A binder that is not the function's own.
        .{ .cycles = 1, .source =
        \\|base| {
        \\    (f, n) = (|{}| n, base)
        \\    (f, n)
        \\}
        },
        // Branches and blocks are not functions, whatever they end in.
        .{ .cycles = 2, .source =
        \\|flag| {
        \\    step = if flag { |n| step(n) } else { |n| n }
        \\    block = {
        \\        |n| block(n)
        \\    }
        \\    (step, block)
        \\}
        },
        // Through a nested function, and a value defined inside a function.
        .{ .cycles = 2, .source =
        \\|same| {
        \\    outer = same(|n| {
        \\        inner = same(|m| (inner, outer, n, m))
        \\        inner
        \\    })
        \\    outer
        \\}
        },
        // Record punning and interpolation are references too.
        .{ .cycles = 2, .source =
        \\|same| {
        \\    pun = same(|{}| { pun })
        \\    text = same(|{}| "${text}")
        \\    (pun, text)
        \\}
        },
    };
    for (cases) |case| {
        errdefer std.debug.print("in:\n{s}\n", .{case.source});
        try testing.expectEqual(case.cycles, try recursiveValueCount(case.source));
    }
}

test "recursive value: recursive functions and references to finished values are accepted" {
    const sources = [_][]const u8{
        // Parentheses around a function change nothing.
        \\|n| {
        \\    count = (|m| if m == 0 0 else count(m - 1))
        \\    count(n)
        \\}
        ,
        // A recursive function defined inside another value's definition.
        \\|same| {
        \\    value = same(|n| {
        \\        again = |m| if m == 0 0 else again(m - 1)
        \\        again(n)
        \\    })
        \\    value
        \\}
        ,
        // A finished sibling.
        \\|same| {
        \\    first = same(|n| n)
        \\    second = same(|n| first(n))
        \\    second
        \\}
        ,
    };
    for (sources) |source| {
        try testing.expectEqual(@as(usize, 0), try recursiveValueCount(source));
    }
}
