//! Regression test for https://github.com/roc-lang/roc/issues/15068.
//!
//! A specialized program must represent a compile-time constant in space
//! proportional to the functions it holds. The constant here is a chain of
//! handlers whose two functions both capture the previous handler, so the
//! paths to the first handler double with every name while the number of
//! distinct functions grows by a fixed amount. The constant's static data and
//! the largest local that holds any part of it must grow no faster than the
//! names do.
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

fn app(comptime name_count: usize) []const u8 {
    @setEvalBranchQuota(100_000);
    comptime var names: []const u8 = "";
    inline for (0..name_count) |index| {
        names = names ++ std.fmt.comptimePrint("{s}\"r{d}\"", .{ if (index == 0) "" else ", ", index });
    }
    return
    \\Handler : { matches : Str -> Bool, run : Str -> Str }
    \\
    \\route : Str -> Handler
    \\route = |name| { matches: |path| path == name, run: |path| "${name}: ${path}" }
    \\
    \\or_else : Handler, Handler -> Handler
    \\or_else = |a, b| {
    \\    matches: |path| (b.matches)(path) or (a.matches)(path),
    \\    run: |path| if (b.matches)(path) (b.run)(path) else (a.run)(path),
    \\}
    \\
    \\names : List(Str)
    \\
    ++ "names = [" ++ names ++ "]\n" ++
        \\
        \\routes : Handler
        \\routes = List.fold(names, route("home"), |acc, name| or_else(acc, route(name)))
        \\
        \\main! = |args| {
        \\    echo!((routes.run)(Str.join_with(args, "")))
        \\    Ok({})
        \\}
    ;
}

const Sizes = struct {
    static_data_bytes: usize,
    largest_local_bytes: usize,
};

var measured: Sizes = undefined;

fn measure(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    const layouts = &lowered.lir_result.layouts;

    var largest_local_bytes: usize = 0;
    for (0..store.locals.len()) |index| {
        const local = store.getLocal(@fromBackingInt(@as(u32, @intCast(index))));
        const size = layouts.sizeAt(layouts.getLayout(local.layout_idx), lowered.target_usize);
        largest_local_bytes = @max(largest_local_bytes, size);
    }

    const exports = try harness.staticDataExports(lowered);
    defer harness.freeStaticDataExports(exports);
    var static_data_bytes: usize = 0;
    for (exports) |data_export| static_data_bytes += data_export.bytes.len;

    measured = .{
        .static_data_bytes = static_data_bytes,
        .largest_local_bytes = largest_local_bytes,
    };
}

fn sizesOf(app_body: []const u8) harness.LowerToLirHarnessError!Sizes {
    try harness.runLoweredInspection(app_body, .{
        .specialization_strategy = .lss,
        .include_internal_static_data = true,
    }, measure);
    return measured;
}

test "issue 15068: a specialized constant whose functions share captures grows linearly" {
    const at_eight = try sizesOf(comptime app(8));
    const at_sixteen = try sizesOf(comptime app(16));

    // Twice the names is at most about twice the size; three times leaves
    // room for alignment.
    if (at_sixteen.static_data_bytes > at_eight.static_data_bytes * 3 or
        at_sixteen.largest_local_bytes > at_eight.largest_local_bytes * 3)
    {
        std.debug.print(
            "8 and 16 names took {d} and {d} bytes of static data, and a largest local of {d} and {d} bytes\n",
            .{
                at_eight.static_data_bytes,
                at_sixteen.static_data_bytes,
                at_eight.largest_local_bytes,
                at_sixteen.largest_local_bytes,
            },
        );
        return error.SpecializedConstantGrewSuperlinearly;
    }
}

/// The same chain built by the running program, one call per link, so that no
/// compile-time constant holds it.
fn runtimeApp(comptime link_count: usize) []const u8 {
    @setEvalBranchQuota(100_000);
    comptime var links: []const u8 = "";
    inline for (0..link_count) |index| {
        links = links ++ std.fmt.comptimePrint("    h{d} = or_else(h{d}, route(\"r{d}\"))\n", .{ index + 1, index, index });
    }
    return
    \\Handler : { matches : Str -> Bool, run : Str -> Str }
    \\
    \\route : Str -> Handler
    \\route = |name| { matches: |path| path == name, run: |path| "${name}: ${path}" }
    \\
    \\or_else : Handler, Handler -> Handler
    \\or_else = |a, b| {
    \\    matches: |path| (b.matches)(path) or (a.matches)(path),
    \\    run: |path| if (b.matches)(path) (b.run)(path) else (a.run)(path),
    \\}
    \\
    \\main! = |args| {
    \\    path = Str.join_with(args, "")
    \\    h0 = route(path)
    \\
    ++ links ++ std.fmt.comptimePrint("    echo!((h{d}.run)(path))\n", .{link_count}) ++
        \\    Ok({})
        \\}
    ;
}

test "issue 15068: closures a program builds over shared captures grow linearly" {
    const at_eight = try sizesOf(comptime runtimeApp(8));
    const at_sixteen = try sizesOf(comptime runtimeApp(16));

    if (at_sixteen.largest_local_bytes > at_eight.largest_local_bytes * 3) {
        std.debug.print("8 and 16 links took a largest local of {d} and {d} bytes\n", .{
            at_eight.largest_local_bytes,
            at_sixteen.largest_local_bytes,
        });
        return error.ClosureGrewSuperlinearly;
    }
}
