//! A hosted declaration's type variables need a source: the host never learns
//! which type a caller chose, so every value it hands Roc at a type mentioning
//! a variable must come from a value Roc handed it at a type mentioning that
//! variable (design.md, hosted declarations).

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

const helpers =
    \\    HostValue := [HostValue(U64)]
    \\    CapabilityHandle := { id : U64 }
    \\    Capability(a) := [Capability(U64)]
    \\    Holder(a) := { value : Box(a) }
    \\    Sink(a) := { put : Box((Box(a) -> {})) }
    \\    Wrapped(a) := { cap : Capability(a) }
    \\    Tagged(x) : [Tagged(U64)]
    \\    Aliased(a) := Tagged(a)
    \\    Chain(a) := [End, Link(Box(Chain(a)))]
    \\    Thunk(a) := { get : Box(({} -> Box(a))) }
    \\    Loop(a) := { step : Box((Box(a) -> Box(a))) }
    \\
;

fn checkHosted(signature: []const u8, valid: bool) TestEnv.TestEnvError!void {
    const source = try std.fmt.allocPrint(std.testing.allocator,
        \\Effect := [].{{
        \\{s}    call! : {s}
        \\}}
    , .{ helpers, signature });
    defer std.testing.allocator.free(source);
    var env = try TestEnv.initHosted("Effect", source);
    defer env.deinit();
    errdefer std.debug.print("hosted case: {s}\n", .{signature});
    if (valid) {
        try env.assertNoErrors();
    } else {
        try env.assertOneTypeError("Hosted Type Variable Has No Source");
    }
}

test "hosted type variables with a source are accepted" {
    for ([_][]const u8{
        // The typed handle fixes `a`.
        "HostValue, Capability(a) => Box(a)",
        // A handle nested in another nominal still fixes `a`.
        "HostValue, Wrapped(a) => Box(a)",
        // A parameter only an alias argument or a recursive use names is a
        // handle's type parameter too.
        "Aliased(a) => Box(a)",
        "Chain(a) => Box(a)",
        // In both an argument and the result.
        "Box(a) => Box(a)",
        "Box(a), Str => Try(Box(a), [Missing])",
        // Only in arguments.
        "Box(a) => {}",
        "Box(a), Box(b) => Str",
        // A callback's result is the host's once it can call the callback.
        "Box(({} -> Box(a))) => Box(a)",
        "Box(({} -> Box(h))), Box((Box(h) -> Box(a))) => Box(a)",
        // A callback the host cannot call is one it never calls.
        "Box((Box(a) -> {})) => {}",
        // A returned function can call a callback with its own argument.
        "Box((Box(b) -> Box(a))) => Box((Box(b) -> Box(a)))",
        // A returned function's argument is the host's inside it.
        "{} => Box((Box(a) -> {}))",
        "{} => Box((Box(a) -> Box(a)))",
        // A returned sink is a function the host gives Roc to call.
        "{} => Sink(a)",
        // A nominal's backing places its argument's value.
        "Holder(a) => Box(a)",
        "Thunk(a) => Box(a)",
        "List(Box(a)) => Box(a)",
        "Try(Box(a), Str) => Box(a)",
        "{ first : Box(a), rest : Str } => (Box(a), U64)",
    }) |signature| try checkHosted(signature, true);
}

test "hosted type variables without a source are rejected" {
    for ([_][]const u8{
        // Only in the result.
        "() => Box(a)",
        "Str => Try(Box(a), [Missing])",
        // Only inside the result's error payload.
        "Str => Try(Str, [Missing(Box(a))])",
        // A handle whose type does not mention `a` fixes nothing.
        "HostValue, CapabilityHandle => Box(a)",
        // A callback's argument is a value the host would have to supply.
        "Box((Box(a) -> {})) => Box(a)",
        // A callback the host can only call with a value it lacks gives it
        // nothing.
        "Box((Box(a) -> Box(a))) => Box(a)",
        // A returned function's argument is the host's only inside it.
        "{} => (Box((Box(a) -> {})), Box(a))",
        // A sink's backing takes `a` as a callback argument.
        "Sink(a) => Box(a)",
        // A callback inside a nominal is still one the host has to call.
        "Loop(a) => Box(a)",
        // Returning a typed handle claims a type the caller chose.
        "Str => Capability(a)",
        "Str => Aliased(a)",
        "Str => Chain(a)",
        // A returned function's result is a value the host supplies.
        "{} => Box(({} -> Box(a)))",
        // One sourced variable does not source another.
        "Box(a) => (Box(a), Box(b))",
    }) |signature| try checkHosted(signature, false);
}

test "hosted type variable without a source names the variable" {
    var env = try TestEnv.initHosted("Effect",
        \\Effect := [].{
        \\    take_seed! : () => Box(seed)
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeError("Hosted Type Variable Has No Source");
    const problem = env.checker.problems.problems.items[0].hosted_type_variable_without_source;
    try std.testing.expectEqualStrings("seed", env.module_env.getIdent(problem.variable.?));
}

test "hosted type variable without a source is found through an aliased signature" {
    var env = try TestEnv.initHosted("Effect",
        \\Effect := [].{
        \\    Taker(a) : () => Box(a)
        \\    take! : Taker(a)
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeError("Hosted Type Variable Has No Source");
}

test "a hosted declaration another hosted rule rejects gets only that error" {
    for ([_]struct { signature: []const u8, title: []const u8 }{
        .{ .signature = "Str => a", .title = "Hosted Type Variable Must Be Boxed" },
        .{ .signature = "Str => [A, ..]", .title = "Host Boundary Requires Closed Rows" },
    }) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator,
            \\Effect := [].{{
            \\    call! : {s}
            \\}}
        , .{case.signature});
        defer std.testing.allocator.free(source);
        var env = try TestEnv.initHosted("Effect", source);
        defer env.deinit();
        errdefer std.debug.print("hosted case: {s}\n", .{case.signature});
        try env.assertOneTypeError(case.title);
    }
}
