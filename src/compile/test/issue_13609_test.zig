//! Regression for https://github.com/roc-lang/roc/issues/13609: a lambda's
//! procedure carries a readable debug name that ties it to the definition
//! containing it, under both specialization strategies.
//!
//! Expected: each lambda below has a debug name that starts with its
//! enclosing definition's name and says which lambda it is (for example
//! `scaled.lambda@...` or `scaled.{closure#0}`). Actual: with `.lss` the
//! lambda procedures have no debug name at all, and with `.boxy` every
//! lambda is named `boxy.lambda`.

const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const source =
    \\scaled : List(U64), U64 -> List(U64)
    \\scaled = |xs, k| xs.map(|x| x * k + 1)
    \\
    \\shifted : List(U64), U64 -> List(U64)
    \\shifted = |xs, k| xs.map(|x| x + k)
    \\
    \\main! = |args| {
    \\    n = args.len() + 1000
    \\    xs = List.repeat(3, n)
    \\    echo!((scaled(xs, n).len() + shifted(xs, n).len()).to_str())
    \\    Ok({})
    \\}
;

test "issue 13609: lambdas have debug names naming their enclosing definition (lss)" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .lss }, expectLambdaDebugNames);
}

test "issue 13609: lambdas have debug names naming their enclosing definition (boxy)" {
    try harness.runLoweredInspection(source, .{ .specialization_strategy = .boxy }, expectLambdaDebugNames);
}

/// Some procedure other than the definition itself is named after each
/// enclosing definition: its lambda.
fn expectLambdaDebugNames(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    for ([_][]const u8{ "scaled", "shifted" }) |outer| {
        var found = false;
        for (0..store.getProcSpecs().len) |index| {
            const id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
            const name = store.procDebugName(id) orelse continue;
            if (name.len > outer.len and std.mem.startsWith(u8, name, outer)) found = true;
        }
        if (!found) {
            std.debug.print("no lambda debug name for `{s}`; procedure debug names:\n", .{outer});
            for (0..store.getProcSpecs().len) |index| {
                const id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
                std.debug.print("  {d}: {s}\n", .{ index, store.procDebugName(id) orelse "(none)" });
            }
        }
        try std.testing.expect(found);
    }
}

/// The harness's platform header puts the first line of a test's source at
/// line 8 of the module.
const local_functions_source =
    \\scaled : List(U64), U64 -> List(U64)
    \\scaled = |xs, k| {
    \\    helper = |x| x * k + 1
    \\    pure = |x| x + 1
    \\    xs.map(|x| helper(pure(x))).map(|y| List.len(List.map([y], |z| z + k)))
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len() + 1000
    \\    xs = List.repeat(3, n)
    \\    echo!(scaled(xs, n).len().to_str())
    \\    Ok({})
    \\}
;

const local_function_names = [_][]const u8{
    // A capturing local function, lifted as a nested procedure.
    "scaled.helper",
    // A local function capturing nothing, promoted to a procedure of its own.
    "scaled.pure",
    "scaled.lambda@12:12",
    "scaled.lambda@12:37",
    // A lambda inside another lambda is named after the nearest enclosing
    // procedure that has a name of its own.
    "scaled.lambda@12:64",
};

test "issue 13609: local functions and lambdas carry their source names (lss)" {
    try harness.runLoweredInspection(local_functions_source, .{ .specialization_strategy = .lss }, expectLocalFunctionNames);
}

test "issue 13609: local functions and lambdas carry their source names (boxy)" {
    try harness.runLoweredInspection(local_functions_source, .{ .specialization_strategy = .boxy }, expectLocalFunctionNames);
}

fn expectLocalFunctionNames(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    for (local_function_names) |expected| {
        var found = false;
        for (0..store.getProcSpecs().len) |index| {
            const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
            if (std.mem.eql(u8, name, expected)) found = true;
        }
        if (!found) {
            std.debug.print("no procedure named `{s}`; procedure debug names:\n", .{expected});
            for (0..store.getProcSpecs().len) |index| {
                std.debug.print("  {d}: {s}\n", .{ index, store.procDebugName(@fromBackingInt(@intCast(index))) orelse "(none)" });
            }
        }
        try std.testing.expect(found);
    }
}

/// A defaulted field's expression has no enclosing procedure, so its lambda
/// is named after the type and the field.
const defaulted_field_source =
    \\Pt := { x : U64, f : U64 -> U64 ?? |v| v + 1 }
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    p : Pt
    \\    p = { x: n }
    \\    echo!((p.f)(n).to_str())
    \\    Ok({})
    \\}
;

test "issue 13609: a defaulted field's lambda is named after its type and field (lss)" {
    try harness.runLoweredInspection(defaulted_field_source, .{ .specialization_strategy = .lss }, expectDefaultedFieldName);
}

test "issue 13609: a defaulted field's lambda is named after its type and field (boxy)" {
    try harness.runLoweredInspection(defaulted_field_source, .{ .specialization_strategy = .boxy }, expectDefaultedFieldName);
}

fn expectDefaultedFieldName(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    try expectProcNamed(lowered, "Pt.f.lambda@8:36");
}

fn expectProcNamed(lowered: *const lir.CheckedPipeline.LoweredProgram, expected: []const u8) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    for (0..store.getProcSpecs().len) |index| {
        const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
        if (std.mem.eql(u8, name, expected)) return;
    }
    std.debug.print("no procedure named `{s}`; procedure debug names:\n", .{expected});
    for (0..store.getProcSpecs().len) |index| {
        std.debug.print("  {d}: {s}\n", .{ index, store.procDebugName(@fromBackingInt(@intCast(index))) orelse "(none)" });
    }
    return error.TestUnexpectedResult;
}

/// Constants' lambdas and local functions begin with the constant's name, `var` binders name
/// their lambdas like declarations do, and a closed list of lambdas inside a
/// function keeps the function's name whether or not it is hoisted into a
/// compile-time root of its own.
const constants_and_vars_source =
    \\handler = {
    \\    k = 3
    \\    |x| x + k
    \\}
    \\
    \\wrap = {
    \\    double = |n| n * 2
    \\    |x| double(x) + 1
    \\}
    \\
    \\counted : List(U64) -> U64
    \\counted = |xs| {
    \\    var $step = |x| x + 1
    \\    $step = |x| x + 2
    \\    n = $step(xs.len())
    \\    table = [|a| a + 1, |a| a * 2]
    \\    table.map(|f| f(n)).len()
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    echo!((handler(n) + wrap(n) + counted([n])).to_str())
    \\    Ok({})
    \\}
;

const constants_and_vars_names = [_][]const u8{
    "handler.lambda@10:5",
    "wrap.double",
    "wrap.lambda@15:5",
    "counted.$step",
    "counted.lambda@23:14",
    "counted.lambda@23:25",
    "counted.lambda@24:15",
};

test "issue 13609: constants and var binders name their lambdas (lss)" {
    try harness.runLoweredInspection(constants_and_vars_source, .{ .specialization_strategy = .lss }, expectConstantsAndVarsNames);
}

test "issue 13609: constants and var binders name their lambdas (boxy)" {
    try harness.runLoweredInspection(constants_and_vars_source, .{ .specialization_strategy = .boxy }, expectConstantsAndVarsNames);
}

fn expectConstantsAndVarsNames(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    for (constants_and_vars_names) |expected| try expectProcNamed(lowered, expected);
}

/// A top-level destructure's lambdas are reached only by the destructure's
/// hoisted roots, and each is named by the binder the destructure gives it.
const destructure_source =
    \\{ greet, punctuation } = { greet: |name| Str.concat("Hello, ", name), punctuation: "!" }
    \\(double, base) = (|n| n * 2, 21)
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    echo!("${greet(n.to_str())}${punctuation}${double(n + base).to_str()}")
    \\    Ok({})
    \\}
;

test "issue 13609: a top-level destructure's lambdas are named by their binders (lss)" {
    try harness.runLoweredInspection(destructure_source, .{ .specialization_strategy = .lss }, expectDestructureNames);
}

test "issue 13609: a top-level destructure's lambdas are named by their binders (boxy)" {
    try harness.runLoweredInspection(destructure_source, .{ .specialization_strategy = .boxy }, expectDestructureNames);
}

fn expectDestructureNames(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    try expectProcNamed(lowered, "greet");
    try expectProcNamed(lowered, "double");
}

fn expectNoProcNamed(lowered: *const lir.CheckedPipeline.LoweredProgram, unexpected: []const u8) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    for (0..store.getProcSpecs().len) |index| {
        const name = store.procDebugName(@fromBackingInt(@intCast(index))) orelse continue;
        if (std.mem.eql(u8, name, unexpected)) {
            std.debug.print("a procedure is named `{s}`\n", .{unexpected});
            return error.TestUnexpectedResult;
        }
    }
}

test "issue 13609: a default's worker is named after its type and field (boxy)" {
    try harness.runLoweredInspection(defaulted_field_source, .{ .specialization_strategy = .boxy }, expectDefaultWorkerName);
}

fn expectDefaultWorkerName(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    try expectProcNamed(lowered, "Pt.f.default");
    try expectNoProcNamed(lowered, "boxy.default");
}
