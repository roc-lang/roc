//! Specialized reads of polymorphic constants whose instance checking named at
//! another type than the read's: one the read lifts into a named type, and one
//! whose row a wider specialization of the reading body includes (design.md
//! "Polymorphic Constants"). The CLI echo suite checks the output of such
//! programs; these lower them with the compiler's invariants checked.
const harness = @import("lower_to_lir_harness.zig");

fn expectSpecializes(comptime app_body: []const u8) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(app_body, .{ .specialization_strategy = .lss });
}

test "a constant's bare tag union is read where a wider annotation has a Try" {
    try expectSpecializes(
        \\stopped = Stop(Ok(1.U64))
        \\
        \\wide : [Send, Stop(Try(U64, U64))]
        \\wide = stopped
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect(wide))
        \\    Ok({})
        \\}
    );
}

test "constants holding functions are read at opaque types inside a list, a tuple and a tag" {
    try expectSpecializes(
        \\Fn :: { call : U64 -> Str }
        \\
        \\bare_list = [{ call: |_| "first" }, { call: |_| "second" }]
        \\
        \\in_list : List(Fn)
        \\in_list = bare_list
        \\
        \\bare_tuple = ({ call: |_| "tuple" }, 1.U64)
        \\
        \\in_tuple : (Fn, U64)
        \\in_tuple = bare_tuple
        \\
        \\bare_tag = Found({ call: |_| "payload" })
        \\
        \\in_tag : [Found(Fn), Lost]
        \\in_tag = bare_tag
        \\
        \\call_last : List(Fn) -> Str
        \\call_last = |fns| match List.last(fns) {
        \\    Ok(x) => (x.call)(1)
        \\    Err(_) => "none"
        \\}
        \\
        \\call_found : [Found(Fn), Lost] -> Str
        \\call_found = |tag| match tag {
        \\    Found(x) => (x.call)(1)
        \\    Lost => "lost"
        \\}
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect((call_last(in_list), (in_tuple.0.call)(1), call_found(in_tag))))
        \\    Ok({})
        \\}
    );
}

test "a method body specialized at a wider result row reads constants at their own row" {
    try expectSpecializes(
        \\closed_value : [Ok(Str), Err(Str)]
        \\closed_value = Ok("cv")
        \\
        \\closed_list : List([Ok(Str), Err(Str)])
        \\closed_list = [Err("first"), Ok("second")]
        \\
        \\last_or : List([Ok(Str), Err(Str)]), [Ok(Str), Err(Str)] -> [Ok(Str), Err(Str)]
        \\last_or = |items, default| match List.last(items) {
        \\    Ok(found) => found
        \\    Err(_) => default
        \\}
        \\
        \\Job := [Pending, Listed].{
        \\    status : Job -> [Ok(Str), Err(Str)]
        \\    status = |job| match job {
        \\        Pending => closed_value
        \\        Listed => last_or(closed_list, closed_value)
        \\    }
        \\}
        \\
        \\describe : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\describe = |x| x.status()
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect((describe(Job.Pending), describe(Job.Listed))))
        \\    Ok({})
        \\}
    );
}
