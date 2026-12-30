//! Interface constraint summaries preserve independent inputs and recursive closure.

const std = @import("std");
const postcheck = @import("postcheck");
const harness = @import("lower_to_lir_harness.zig");

test "interface summaries replay independent generic inputs like a fresh expansion" {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
        \\identity = |value| value
        \\through = |value| identity(value)
        \\render = |value| Json.to_str(through(value))
        \\main! = |args| {
        \\    echo!(render(args))
        \\    echo!(render(args))
        \\    echo!(render({ name: "first", value: 42 }))
        \\    echo!(render({ name: "second", value: 43 }))
        \\    Ok({})
        \\}
    , &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_summary_hits > 0);
    try std.testing.expect(diagnostics.specialization.interface_summary_unchanged_hits > 0);
}

test "interface summaries share one expansion across parametric instantiations and replay like a fresh expansion" {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
        \\count_items : List(a) -> U64
        \\count_items = |items| items.len()
        \\main! = |_args| {
        \\    echo!(count_items([1.U8, 2.U8]).to_str())
        \\    echo!(count_items(["a", "b", "c"]).to_str())
        \\    Ok({})
        \\}
    , &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_parametric_requests >= 2);
    try std.testing.expect(diagnostics.specialization.interface_summary_hits > 0);
}

test "interface summaries finish mutually recursive components before reuse and replay like a fresh expansion" {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
        \\first : a, U64 -> Try(a, [Oops])
        \\first = |value, count| if count == 0 Ok(value) else second(value, count - 1)
        \\second : a, U64 -> Try(a, [Oops])
        \\second = |value, count| if count == 0 Err(Oops) else first(value, count - 1)
        \\main! = |args| {
        \\    echo!(Str.inspect(first(args, 2)))
        \\    echo!(Str.inspect(first(args, 3)))
        \\    echo!(Str.inspect(second({ label: "recursive" }, 2)))
        \\    echo!(Str.inspect(second({ label: "recursive" }, 3)))
        \\    Ok({})
        \\}
    , &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_summary_hits > 0);
}

test "interface summaries preserve open codec errors across worker store relocation" {
    try harness.expectSpecializationParallelismDeterministicLir(
        \\inner : {} -> Try({}, [Oops])
        \\inner = |{}| Ok({})
        \\outer : {} -> Try({}, [Oops])
        \\outer = |{}| inner({})
        \\decode = |body| {
        \\    result : Try({ foo : Str }, _)
        \\    result = Json.parse(body)
        \\    match result {
        \\        Err(err) => Err(Wrong(err))
        \\        Ok(_) => Ok({})
        \\    }
        \\}
        \\main! = |args| {
        \\    outer({})?
        \\    outer({})?
        \\    decode(Str.join_with(args, ""))
        \\}
    );
}

test "interface summaries include codec constraints discovered after a recursive edge and replay like a fresh expansion" {
    try harness.expectInterfaceSummaryReplayFaithfulLir(
        \\decode = |body| {
        \\    parsed : Try({ foo : Str }, _)
        \\    parsed = Json.parse(body)
        \\    match parsed {
        \\        Err(err) => Err(Wrong(err))
        \\        Ok(_) => Ok({})
        \\    }
        \\}
        \\first : Str, U64 -> Try({}, _)
        \\first = |body, count| if count > 0 second(body, count - 1) else decode(body)
        \\second : Str, U64 -> Try({}, _)
        \\second = |body, count| if count > 0 first(body, count - 1) else Err(Stopped)
        \\main! = |args| {
        \\    body = Str.join_with(args, "")
        \\    first(body, 2)?
        \\    first(body, 3)?
        \\    second(body, 2)?
        \\    second(body, 3)
        \\}
    );
}

test "interface summaries share one expansion across user nominal container instantiations and replay like a fresh expansion" {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
        \\Chain(a) := [End, Next(a, Chain(a))].{
        \\    length : Chain(a) -> U64
        \\    length = |chain| length_help(chain, 0)
        \\}
        \\length_help : Chain(a), U64 -> U64
        \\length_help = |chain, count| match chain {
        \\    End => count
        \\    Next(_, rest) => length_help(rest, count + 1)
        \\}
        \\bytes : Chain(U8)
        \\bytes = Next(1, Next(2, End))
        \\words : Chain(Str)
        \\words = Next("a", Next("b", Next("c", End)))
        \\main! = |_args| {
        \\    echo!(Chain.length(bytes).to_str())
        \\    echo!(Chain.length(words).to_str())
        \\    Ok({})
        \\}
    , &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_parametric_requests >= 2);
    try std.testing.expect(diagnostics.specialization.interface_summary_hits > 0);
}

test "interface summary replay of mutually recursive methods of an imported parametric container lowers like a fresh expansion" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "Index.roc", .data =
        \\Index(a) :: [Empty, Branch(List(Box(Index(a)))), Value(U64, a)].{
        \\    empty : {} -> Index(a)
        \\    empty = |{}| Empty
        \\    get : Index(a), U64 -> Try(a, [Missing])
        \\    get = |index, key| match index {
        \\        Empty => Err(Missing)
        \\        Value(stored_key, value) => if stored_key == key Ok(value) else Err(Missing)
        \\        Branch(children) => get(Box.unbox(children.get(key % 16) ?? crash "invalid branch"), key / 16)
        \\    }
        \\    set : Index(a), U64, a -> Index(a)
        \\    set = |index, key, value| match index {
        \\        Empty => Value(key, value)
        \\        Value(stored_key, previous) => if stored_key == key Value(key, value) else {
        \\            children = List.repeat(Box.box(Empty), 16)
        \\            with_previous = children.set(stored_key % 16, Box.box(Value(stored_key / 16, previous))) ?? crash "invalid split"
        \\            set_child(with_previous, key, value)
        \\        }
        \\        Branch(children) => set_child(children, key, value)
        \\    }
        \\    set_child : List(Box(Index(a))), U64, a -> Index(a)
        \\    set_child = |children, key, value|
        \\        Branch(children.update(key % 16, |child| Box.box(set(Box.unbox(child), key / 16, value))) ?? crash "invalid update")
        \\    remove : Index(a), U64 -> Index(a)
        \\    remove = |index, key| match index {
        \\        Empty => Empty
        \\        Value(stored_key, _) => if stored_key == key Empty else index
        \\        Branch(children) => Branch(children.update(key % 16, |child| Box.box(remove(Box.unbox(child), key / 16))) ?? crash "invalid removal")
        \\    }
        \\}
    });
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "app.roc", .data =
        \\app [main!] { pf: platform "./platform.roc" }
        \\import Index
        \\Action(a) := [Done, Update(a), Batch(List(Action(a)))]
        \\Route(a) : { id : U64, fire : a -> Action(a) }
        \\register! : List(Route(a)), Index(Route(a)) => Index(Route(a))
        \\register! = |routes, index| {
        \\    var $routes = index
        \\    for route in routes {
        \\        $routes = Index.set($routes, route.id, route)
        \\    }
        \\    $routes
        \\}
        \\main! = |args| {
        \\    key = List.len(args)
        \\    counts : Index(Route({ count : U64 }))
        \\    counts = register!([{ id: key, fire: |model| Update({ count: model.count + 1.U64 }) }, { id: key + 16, fire: |_| Done }], Index.empty({}))
        \\    if Index.get(counts, key).is_ok() Ok({}) else Err(Exit(1))
        \\}
    });
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args| match main!(args) {
        \\    Ok({}) => 0
        \\    Err(Exit(code)) => code
        \\    Err(_) => 1
        \\}
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(io, "app.roc", gpa);
    defer gpa.free(app_path);
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectAppPathInterfaceSummaryReplayFaithfulLirWithDiagnostics(app_path, &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_parametric_requests >= 2);
}

// `run`'s `Ok` payload is a checked variable nothing constrains, whose
// recorded default is the empty tag union. Every call after the first relates
// `outer`'s and `middle`'s interfaces from completed summaries, so a replay
// that closed the request's open leaf to that default early would change what
// dispatch evidence, reachability, and specialization identity read.
const open_leaf_forwarding =
    \\outer = |hooks| {
    \\    _ = hooks.get
    \\    middle(hooks)
    \\}
    \\middle = |hooks| {
    \\    get = hooks.get
    \\    _ = get("name")
    \\    run = hooks.run
    \\    output = run()?
    \\    parse(output.trim())
    \\}
    \\parse : Str -> Try(I32, _)
    \\parse = |_s| Ok(1)
    \\
;

test "interface summary replay of an open request leaf lowers like a fresh expansion within one body" {
    try harness.expectInterfaceSummaryReplayFaithfulLir(open_leaf_forwarding ++
        \\main! = |_args| {
        \\    hooks = { run: || Err(CommandNotFound), get: |_name| "x" }
        \\    _ = outer(hooks)
        \\    _ = outer(hooks)
        \\    Ok({})
        \\}
    );
}

test "interface summary replay of an open request leaf lowers like a fresh expansion across bodies" {
    try harness.expectInterfaceSummaryReplayFaithfulLir(open_leaf_forwarding ++
        \\first = |hooks| outer(hooks)
        \\second = |hooks| outer(hooks)
        \\main! = |_args| {
        \\    hooks = { run: || Err(CommandNotFound), get: |_name| "x" }
        \\    _ = first(hooks)
        \\    _ = second(hooks)
        \\    Ok({})
        \\}
    );
}

test "interface summary replay into a body's finished request lowers like a fresh expansion" {
    // `report` and `measure` lower as deferred bodies whose roots are imported
    // from their sealed requests, so their own requests carry finished-type
    // witnesses that the caller's expansion of the same callees did not.
    try harness.expectInterfaceSummaryReplayFaithfulLir(
        \\Pair(a) := { first : a, second : a }.{
        \\    both : Pair(a) -> List(a)
        \\    both = |pair| [pair.first, pair.second]
        \\}
        \\count : List(a) -> U64
        \\count = |items| items.len()
        \\measure : Pair(a) -> U64
        \\measure = |pair| count(Pair.both(pair))
        \\report : Pair(a) -> Str
        \\report = |pair| measure(pair).to_str()
        \\main! = |_args| {
        \\    echo!(report({ first: "x", second: "y" }))
        \\    echo!(report({ first: 1.U8, second: 2.U8 }))
        \\    echo!(measure({ first: "z", second: "w" }).to_str())
        \\    Ok({})
        \\}
    );
}

test "interface summaries of local functions preserve enclosing variables and replay like a fresh expansion" {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
        \\collect = |seed, items| {
        \\    pair = |value| (seed, value)
        \\    both = |value| {
        \\        wrap = |inner| (pair(inner), pair(value))
        \\        (wrap(value), wrap("local"))
        \\    }
        \\    (both(items), both(1), both(2), pair(items))
        \\}
        \\main! = |args| {
        \\    echo!(Str.inspect(collect(args.len(), ["a"])))
        \\    echo!(Str.inspect(collect("seed", [1.U8])))
        \\    Ok({})
        \\}
    , &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_summary_hits > 0);
}

test "interface summaries of local functions with requirements replay like a fresh expansion" {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
        \\Celsius := { degrees : I64 }.{
        \\    label : Celsius -> Str
        \\    label = |celsius| celsius.degrees.to_str()
        \\}
        \\Name := { text : Str }.{
        \\    label : Name -> Str
        \\    label = |name| name.text
        \\}
        \\describe : a, List(b) -> Str where [a.label : a -> Str, b.label : b -> Str]
        \\describe = |first, rest| {
        \\    show = |value| value.label()
        \\    twice = |value| "${show(value)} ${show(value)} ${show(first)}"
        \\    tail = match rest {
        \\        [item, ..] => twice(item)
        \\        [] => ""
        \\    }
        \\    "${twice(first)} ${twice(first)} ${tail}"
        \\}
        \\main! = |args| {
        \\    echo!(describe(Celsius.{ degrees: 21 }, [Name.{ text: "a" }]))
        \\    echo!(describe(Name.{ text: "b" }, [Celsius.{ degrees: args.len().to_i64_wrap() }]))
        \\    Ok({})
        \\}
    , &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_summary_hits > 0);
}

test "interface summaries of local functions inside a recursive component replay like a fresh expansion" {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
        \\countdown = |value, count| {
        \\    next = |inner| if count == 0 inner else countdown(inner, count - 1)
        \\    again = |inner| if count == 1 next(inner) else next(inner)
        \\    if count == 2 again(value) else again(value)
        \\}
        \\nested = |value, count| {
        \\    boxed = |item| if count == 0 [item] else nested(item, count - 1)
        \\    if count == 1 boxed(value) else boxed(value)
        \\}
        \\main! = |args| {
        \\    echo!(countdown("done", args.len()))
        \\    echo!(countdown(7.U8, args.len()).to_str())
        \\    echo!(Str.inspect(nested("item", args.len())))
        \\    echo!(Str.inspect(nested({ x: 1.U8 }, 3)))
        \\    Ok({})
        \\}
    , &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_summary_hits > 0);
}

// `measure` is generic, so its summary, which holds what `depth` relates at each
// type it recurs at, is replayed for its second instantiation.
test "interface summaries of an annotated local function recurring at another type replay like a fresh expansion" {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectInterfaceSummaryReplayFaithfulLirWithDiagnostics(
        \\measure = |seed, label| {
        \\    depth : a, U64 -> U64
        \\    depth = |_, left| if left == 0 seed else depth("again", left - 1)
        \\    (depth(1.U8, 2) + depth("text", 3) + depth([1.I64], 1) + depth(label, 2), label)
        \\}
        \\main! = |args| {
        \\    echo!(measure(args.len(), "first").0.to_str())
        \\    echo!(measure(4, 2.U8).0.to_str())
        \\    Ok({})
        \\}
    , &diagnostics);
    try std.testing.expect(diagnostics.specialization.interface_summary_hits > 0);
}

/// A generic `describe` that calls `callees` closed functions, requested at
/// two instantiations.
fn closedCalleesApp(comptime callees: usize) []const u8 {
    comptime {
        var src: []const u8 = "Reading : { count : U64, unit : Str }\n\n";
        for (0..callees) |index| {
            src = src ++ std.fmt.comptimePrint(
                \\label{d} : Reading, U64 -> Str
                \\label{d} = |reading, extra| "${{reading.unit}}${{(reading.count + extra).to_str()}}"
                \\
            , .{ index, index });
        }
        src = src ++ "describe = |value, reading| {\n    parts = [";
        for (0..callees) |index| {
            src = src ++ std.fmt.comptimePrint("label{d}(reading, {d}), ", .{ index, index });
        }
        src = src ++
            \\]
            \\    (value, Str.join_with(parts, ","))
            \\}
            \\main! = |args| {
            \\    reading = { count: args.len(), unit: "u" }
            \\    (_, first) = describe(1.U8, reading)
            \\    (_, second) = describe("text", reading)
            \\    echo!(first)
            \\    echo!(second)
            \\    Ok({})
            \\}
            \\
        ;
        return src;
    }
}

fn closedCalleeDiagnostics(app_body: []const u8) harness.LowerToLirHarnessError!postcheck.Monotype.Lower.Diagnostics {
    var diagnostics: postcheck.Monotype.Lower.Diagnostics = .{};
    try harness.expectLowersToLirWithOptions(app_body, .{
        .monotype_only = true,
        .monotype_diagnostics_out = &diagnostics,
    });
    return diagnostics;
}

test "interface relations never relate or expand a closed callee requested at its own type" {
    const few = (try closedCalleeDiagnostics(comptime closedCalleesApp(1))).specialization;
    const many = (try closedCalleeDiagnostics(comptime closedCalleesApp(9))).specialization;

    // Every dependency on a closed function reaches its checked root alone.
    try std.testing.expect(many.interface_closed_unrelated > few.interface_closed_unrelated);
    try std.testing.expectEqual(few.interface_closed_relations, many.interface_closed_relations);
    // So eight more of them expand nothing and replay nothing.
    try std.testing.expectEqual(few.interface_summary_expansions, many.interface_summary_expansions);
    try std.testing.expectEqual(few.interface_summary_hits, many.interface_summary_hits);
}
