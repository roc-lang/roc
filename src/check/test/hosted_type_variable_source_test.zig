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
    \\
;

fn checkHosted(signature: []const u8, valid: bool) !void {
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
        // In both an argument and the result.
        "Box(a) => Box(a)",
        "Box(a), Str => Try(Box(a), [Missing])",
        // Only in arguments.
        "Box(a) => {}",
        "Box(a), Box(b) => Str",
        // A callback's result flows to the host.
        "Box(({} -> Box(a))) => Box(a)",
        // A returned function's argument flows to the host.
        "{} => Box((Box(a) -> {}))",
        // A returned sink is a function the host gives Roc to call.
        "{} => Sink(a)",
        // A nominal's backing places its argument's value.
        "Holder(a) => Box(a)",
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
        "Box((Box(a) -> {})) => {}",
        "Box((Box(a) -> {})) => Box(a)",
        // A sink's backing takes `a` as a callback argument.
        "Sink(a) => Box(a)",
        // Returning a typed handle claims a type the caller chose.
        "Str => Capability(a)",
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
