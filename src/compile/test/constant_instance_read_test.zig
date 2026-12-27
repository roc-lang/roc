//! Specialized reads of polymorphic constants whose instance checking named at
//! another type than the read's: one the read lifts into a named type, and one
//! whose row a wider specialization of the reading body includes (design.md
//! "Polymorphic Constants"). The CLI echo suite checks the output of such
//! programs; these lower them with the compiler's invariants checked.
const std = @import("std");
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

const platform_header =
    \\platform ""
    \\    requires {} { main : Str -> Str }
    \\    exposes [Items]
    \\    packages {}
    \\    provides { "app_main": main_for_host }
    \\    targets: { x64glibc: { inputs: [app] } }
    \\
    \\import Items
    \\
    \\main_for_host : Str -> Str
    \\main_for_host = |t| main(t).concat(start)
    \\
    \\
;

const app_header =
    \\app [main] { pf: platform "./platform/main.roc" }
    \\
    \\import pf.Items
    \\
    \\
;

/// How many orders of module keys each platform program is lowered in. The
/// key order follows every module's bytes, so each variant ends its files in
/// a comment of its own.
const key_order_count = 12;

/// Lower a platform whose compile-time evaluation reads constants of its
/// module `Items` that the app also reads. The platform is evaluated first, so
/// a root of the app's holds no value there, wherever its module's key sorts.
fn expectSpecializesInEveryKeyOrder(comptime items: []const u8, comptime platform_body: []const u8, comptime app_body: []const u8) harness.LowerToLirHarnessError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    for (0..key_order_count) |n| {
        var tmp = std.testing.tmpDir(.{});
        defer tmp.cleanup();
        try tmp.dir.createDirPath(io, "platform");
        const files = [_][2][]const u8{
            .{ "app.roc", app_header ++ app_body },
            .{ "platform/main.roc", platform_header ++ platform_body },
            .{ "platform/Items.roc", items },
        };
        for (files) |file| {
            const data = try std.fmt.allocPrint(gpa, "{s}\n# {d}\n", .{ file[1], n });
            defer gpa.free(data);
            try tmp.dir.writeFile(io, .{ .sub_path = file[0], .data = data });
        }
        const app_path = try tmp.dir.realPathFileAlloc(io, "app.roc", gpa);
        defer gpa.free(app_path);
        try harness.expectAppPathLowersToLirWithOptions(app_path, .{ .specialization_strategy = .lss });
    }
}

test "a platform and its app read one constant at the nominal type its own type lifts to" {
    try expectSpecializesInEveryKeyOrder(
        \\Items :: [].{
        \\    Counter := { n : U64 }.{
        \\        id = { f: |x| x.n }.f
        \\    }
        \\
        \\    one : Counter
        \\    one = { n: 1 }
        \\}
    ,
        \\start : Str
        \\start = Items.one.id().to_str()
    ,
        \\main : Str -> Str
        \\main = |t| t.concat(Items.one.id().to_str())
    );
}

test "a platform's wider specialization passes over the app's instances of a constant" {
    try expectSpecializesInEveryKeyOrder(
        \\Items :: [].{
        \\    closed_value : [Ok(Str), Err(Str)]
        \\    closed_value = Ok("cv")
        \\
        \\    Job := [Pending].{
        \\        status : Job -> [Ok(Str), Err(Str)]
        \\        status = |Pending| closed_value
        \\    }
        \\
        \\    describe : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
        \\    describe = |x| x.status()
        \\
        \\    pending : Job
        \\    pending = Pending
        \\}
    ,
        \\start : Str
        \\start = Str.inspect(Items.describe(Items.pending))
    ,
        \\narrow : [Ok(Str), Err(Str)]
        \\narrow = Items.closed_value
        \\
        \\wide : [Ok(Str), Err(Str), Extra]
        \\wide = Items.closed_value
        \\
        \\main : Str -> Str
        \\main = |t| t.concat(Str.inspect((narrow, wide)))
    );
}

test "a platform's inspection computes a constant only the app has an instance root of" {
    try expectSpecializesInEveryKeyOrder(
        \\Items :: [].{
        \\    empty = []
        \\
        \\    Bag(a) := { items : List(a) }.{
        \\        to_inspect : Bag(a) -> Str
        \\        to_inspect = |bag| bag.items.concat(empty).len().to_str()
        \\    }
        \\
        \\    bag : Bag(Str)
        \\    bag = { items: ["a"] }
        \\}
    ,
        \\start : Str
        \\start = Str.inspect(Items.bag)
    ,
        \\none : List(Str)
        \\none = Items.empty
        \\
        \\main : Str -> Str
        \\main = |t| t.concat(none.len().to_str())
    );
}
