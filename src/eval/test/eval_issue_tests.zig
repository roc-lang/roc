//! Focused regression repros for GitHub issues.

const TestCase = @import("parallel_runner.zig").TestCase;

const issue806RightmostField = "value.b.b.b.b.b.b.b.b.b.b.b.b";

const issue806LargeAggregateSource =
    \\R1 : { a : U64, b : U64 }
    \\R2 : { a : R1, b : R1 }
    \\R3 : { a : R2, b : R2 }
    \\R4 : { a : R3, b : R3 }
    \\R5 : { a : R4, b : R4 }
    \\R6 : { a : R5, b : R5 }
    \\R7 : { a : R6, b : R6 }
    \\R8 : { a : R7, b : R7 }
    \\R9 : { a : R8, b : R8 }
    \\R10 : { a : R9, b : R9 }
    \\R11 : { a : R10, b : R10 }
    \\R12 : { a : R11, b : R11 }
    \\
    \\Wrapped := [Payload(R12)]
    \\
    \\make1 : U64 -> R1
    \\make1 = |n| { a: n, b: n + 1 }
    \\
    \\make2 : U64 -> R2
    \\make2 = |n| { a: make1(n), b: make1(n + 2) }
    \\
    \\make3 : U64 -> R3
    \\make3 = |n| { a: make2(n), b: make2(n + 4) }
    \\
    \\make4 : U64 -> R4
    \\make4 = |n| { a: make3(n), b: make3(n + 8) }
    \\
    \\make5 : U64 -> R5
    \\make5 = |n| { a: make4(n), b: make4(n + 16) }
    \\
    \\make6 : U64 -> R6
    \\make6 = |n| { a: make5(n), b: make5(n + 32) }
    \\
    \\make7 : U64 -> R7
    \\make7 = |n| { a: make6(n), b: make6(n + 64) }
    \\
    \\make8 : U64 -> R8
    \\make8 = |n| { a: make7(n), b: make7(n + 128) }
    \\
    \\make9 : U64 -> R9
    \\make9 = |n| { a: make8(n), b: make8(n + 256) }
    \\
    \\make10 : U64 -> R10
    \\make10 = |n| { a: make9(n), b: make9(n + 512) }
    \\
    \\make11 : U64 -> R11
    \\make11 = |n| { a: make10(n), b: make10(n + 1024) }
    \\
    \\make12 : U64 -> R12
    \\make12 = |n| { a: make11(n), b: make11(n + 2048) }
    \\
    \\wrap : U64 -> Wrapped
    \\wrap = |n| Payload(make12(n))
    \\
    \\main = match wrap(1) {
++ "    Payload(value) => " ++ issue806RightmostField ++ "\n" ++
    \\}
;

// https://github.com/roc-lang/roc/issues/9658
// A scanner loop carrying several refcounted mutable Str states whose alias
// groups merge and re-split across iterations. The distinct
// (alias-partition x balance) entry summaries at the loop join grow like
// the Bell number of the state count, which overflowed the ARC borrow
// certifier's old per-summary enumeration budget and left the procedure
// unverified; the lattice-join fixpoint must certify it outright (debug
// builds run the certifier on every backend compile in this suite).
const issue9658ScannerSource =
    \\scan : Str -> Str
    \\scan = |raw| {
    \\    var $remaining = Str.trim_start(raw)
    \\    var $keys = ""
    \\    var $vals = ""
    \\    var $last_key = ""
    \\    var $pending = ""
    \\    var $keep = True
    \\    var $valid = True
    \\
    \\    while $keep {
    \\        if Str.starts_with($remaining, ";") {
    \\            $remaining = Str.drop_prefix($remaining, ";")
    \\            $keep = False
    \\        } else if Str.starts_with($remaining, "k") {
    \\            $pending = Str.concat($last_key, "k")
    \\            $last_key = $pending
    \\            $keys = Str.concat($keys, "k")
    \\            $remaining = Str.drop_prefix($remaining, "k")
    \\        } else if Str.starts_with($remaining, "v") {
    \\            $vals = Str.concat($vals, $last_key)
    \\            $pending = $vals
    \\            $remaining = Str.drop_prefix($remaining, "v")
    \\        } else if Str.starts_with($remaining, ",") {
    \\            $last_key = $pending
    \\            $remaining = Str.drop_prefix($remaining, ",")
    \\        } else {
    \\            $valid = False
    \\            $keep = False
    \\        }
    \\    }
    \\
    \\    if $valid Str.concat($keys, $vals) else "invalid"
    \\}
    \\
    \\main = scan("kkv,kv;")
;

// https://github.com/roc-lang/roc/issues/10703
// A `var` initialized as a bare alias of another in-scope variable
// (`var $line_start = cluster_start`) must not hijack the initializer's
// binder: SpecConstr's loop-state specialization used to install the
// loop-carried slot value under `cluster_start`'s binder, so every read of
// `cluster_start` inside the loop tracked `$line_start` instead. Correct runs
// sum 1 + line_start per line (40 + 780 = 820 for count 40); the corrupted
// lowering zeroed the `start - prefix_start` term and returned 40.
const issue10703LineLayoutSource =
    \\{
    \\    list_at = |items, index| match List.get(items, index) {
    \\        Err(OutOfBounds) => crash "validated index escaped"
    \\        Ok(value) => value
    \\    }
    \\
    \\    range_end = |range| range.start + range.length
    \\
    \\    append_line = |total, clusters, prefix_start, start, end| {
    \\        first = list_at(clusters, start)
    \\        last = list_at(clusters, end - 1)
    \\        scalar_count = range_end(last.scalars) - first.scalars.start
    \\        total + scalar_count + (start - prefix_start)
    \\    }
    \\
    \\    build_range = |clusters, boundaries, cluster_start, cluster_end| {
    \\        var $line_start = cluster_start
    \\        var $candidate = cluster_start + 1
    \\        var $total = 0.U64
    \\        while $line_start < cluster_end {
    \\            boundary = list_at(boundaries, $candidate)
    \\            if boundary == 1 {
    \\                $total = append_line($total, clusters, cluster_start, $line_start, $candidate)
    \\                $line_start = $candidate
    \\                $candidate = $line_start + 1
    \\            } else {
    \\                $candidate = $candidate + 1
    \\            }
    \\        }
    \\        $total
    \\    }
    \\
    \\    make_clusters = |count| {
    \\        var $clusters = []
    \\        var $index = 0.U64
    \\        while $index < count {
    \\            $clusters = $clusters.append({ scalars: { length: 1.U64, start: $index } })
    \\            $index = $index + 1
    \\        }
    \\        $clusters
    \\    }
    \\
    \\    make_boundaries = |count| {
    \\        var $boundaries = []
    \\        var $index = 0.U64
    \\        while $index <= count {
    \\            $boundaries = $boundaries.append(1.U64)
    \\            $index = $index + 1
    \\        }
    \\        $boundaries
    \\    }
    \\
    \\    Str.inspect(build_range(make_clusters(40), make_boundaries(40), 0.U64, 40))
    \\}
;

// The dual-alias variant of issue 10703: two loop variables initialized from
// the same in-scope variable (`base`). Both slots used to claim `base`'s
// binder and one arbitrarily won, so reads of `base` inside the loop tracked
// that slot's carried value. Correct runs add base (3) on each of the 6
// iterations and then the final `$mark` (8): 26; the corrupted lowering
// tracked `$i` and returned 3+4+5+6+7+8 plus 8 = 41.
const issue10703DualAliasSource =
    \\{
    \\    walk = |base, limit| {
    \\        var $i = base
    \\        var $mark = base
    \\        var $total = 0.U64
    \\        while $i < limit {
    \\            $total = $total + base
    \\            $mark = $i
    \\            $i = $i + 1
    \\        }
    \\        $total + $mark
    \\    }
    \\
    \\    Str.inspect(walk(3.U64, 9))
    \\}
;

// https://github.com/roc-lang/roc/issues/11377
const issue11377GenericNominalCollectionSource =
    \\RowsIndex(key, value) := [IndexEmpty, IndexNode({ key : key, value : value })].{
    \\    empty : () -> RowsIndex(key, value)
    \\    empty = || IndexEmpty
    \\
    \\    get : RowsIndex(key, value), key -> Try(value, [Missing])
    \\    get = |tree, _key| match tree {
    \\        IndexEmpty => Err(Missing)
    \\        IndexNode(node) => Ok(node.value)
    \\    }
    \\
    \\    insert : RowsIndex(key, value), key, value -> RowsIndex(key, value)
    \\    insert = |tree, key, value| match tree {
    \\        IndexEmpty => IndexNode({ key, value })
    \\        IndexNode(_node) => IndexNode({ key, value })
    \\    }
    \\}
    \\
    \\RowsSlotCell(item) : [RowsSlotLive(item)]
    \\
    \\RowsBuild(item) : {
    \\    chunks : RowsIndex(U64, RowsSlotCell(item)),
    \\    key_index : RowsIndex(Str, U64),
    \\}
    \\
    \\RowsError : [DuplicateKey(Str)]
    \\
    \\rows_build_fresh_loop : List(item), (item -> Str), U64, RowsBuild(item) -> Try(RowsBuild(item), RowsError)
    \\rows_build_fresh_loop = |items, key_of, index, build|
    \\    if index == items.len() {
    \\        Ok(build)
    \\    } else {
    \\        item = items.get(index) ?? crash "Rows input length changed during construction"
    \\        key = key_of(item)
    \\        match build.key_index.get(key) {
    \\            Ok(_) => Err(DuplicateKey(key))
    \\            Err(_) => rows_build_fresh_loop(
    \\                items,
    \\                key_of,
    \\                index + 1,
    \\                {
    \\                    chunks: build.chunks.insert(index, RowsSlotLive(item)),
    \\                    key_index: build.key_index.insert(key, index),
    \\                },
    \\            )
    \\        }
    \\    }
    \\
    \\Rows(item) :: [Rows(RowsBuild(item))].{
    \\    from_list : List(item), (item -> Str) -> Try(Rows(item), RowsError)
    \\    from_list = |items, key_of| match rows_build_fresh_loop(items, key_of, 0, { chunks: RowsIndex.empty(), key_index: RowsIndex.empty() }) {
    \\        Ok(built) => Ok(Rows(built))
    \\        Err(DuplicateKey(key)) => Err(DuplicateKey(key))
    \\    }
    \\}
    \\
    \\main = match Rows.from_list([{ key: "same" }, { key: "same" }], |item| item.key) {
    \\    Err(DuplicateKey(key)) => key
    \\    Ok(_) => "no duplicate"
    \\}
;

/// Public value `tests`.
pub const tests = [_]TestCase{
    .{
        .name = "issue 12505: record tuple and tag snapshots survive loop updates",
        .source =
        \\{
        \\    make = |n| { a: n, b: n + 1, text: Str.concat("a heap allocated aggregate field: ", n.to_str()), items: [n, n + 2] }
        \\    var $index = 0.U64
        \\    var $state = make($index)
        \\    var $sum = 0.U64
        \\    while $index < 6 {
        \\        snapshot = $state
        \\        pair = (snapshot, $index)
        \\        wrapped = if $index == 1 Empty else Full(pair)
        \\        $index = $index + 1
        \\        $state = make($index)
        \\        $sum = $sum + match wrapped {
        \\            Empty => 0
        \\            Full((old, old_index)) => old.a + old.b + old_index + old.items.len().to_u64() + Str.count_utf8_bytes(old.text).to_u64()
        \\        }
        \\    }
        \\    $sum.to_str()
        \\}
        ,
        .expected = .{ .inspect_str = "\"232\"" },
    },
    .{
        .name = "issue 11992: local value holding a function that refers to it is rejected",
        .source_kind = .module,
        .source =
        \\Thing := { call : {} -> [Again(Thing), Done] }
        \\main = {
        \\    thing : Thing
        \\    thing = { call: |{}| Again(thing) }
        \\    match (thing.call)({}) {
        \\        Again(_) => "again"
        \\        Done => "done"
        \\    }
        \\}
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "issue 11992: unannotated local value holding a function that refers to it is rejected",
        .source_kind = .module,
        .source =
        \\main = {
        \\    t = { call: |{}| Again(t), n: 3 }
        \\    t.n
        \\}
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "issue 11737: independent calls select different nested method targets",
        .source_kind = .module,
        .source =
        \\Runner :: {}.{
        \\    run = |_, body| body({}).repeat(3)
        \\}
        \\demo : Runner -> (Str, List(List(U64)))
        \\demo = |runner| (runner.run(|{}| "a"), runner.run(|{}| [1.U64]))
        \\main = demo(Runner.{})
        ,
        .expected = .{ .inspect_str = "(\"aaa\", [[1], [1], [1]])" },
    },
    .{
        .name = "issue 11737: independent nominal calls preserve nested evidence and distinct results",
        .source_kind = .module,
        .source =
        \\Db(deps) :: { deps : deps }.{
        \\    run = |db, body| {
        \\        fetch = db.deps.fetch
        \\        repeated = fetch({}).repeat(3)
        \\        (repeated, body({}))
        \\    }
        \\}
        \\demo : Db({ fetch : {} -> Str }) -> ((Str, Str), (Str, U64))
        \\demo = |db| (db.run(|{}| "a"), db.run(|{}| 42.U64))
        \\forward = |db| demo(db)
        \\main = forward(Db.{ deps: { fetch: |{}| "x" } })
        ,
        .expected = .{ .inspect_str = "((\"xxx\", \"a\"), (\"xxx\", 42))" },
    },
    .{
        .name = "issue 11737: stored generic function retains independent callable contracts",
        .source_kind = .module,
        .source =
        \\Db(deps) :: { deps : deps }.{
        \\    run = |db, body| {
        \\        fetch = db.deps.fetch
        \\        (fetch({}).concat("y"), body({}))
        \\    }
        \\}
        \\demo = |db| (db.run(|{}| "a"), db.run(|{}| "b"))
        \\saved = { invoke: demo }
        \\main = {
        \\    invoke = saved.invoke
        \\    invoke(Db.{ deps: { fetch: |{}| "x" } })
        \\}
        ,
        .expected = .{ .inspect_str = "((\"xy\", \"a\"), (\"xy\", \"b\"))" },
    },
    .{
        .name = "issue 11661: closure relaxation preserves previous loop list",
        .source_kind = .module,
        .source =
        \\answer : U64 -> Str
        \\answer = |n| {
        \\    edges = List.map_with_index(List.repeat(0, n - 1), |_, i| { from: n - 1 - i, to: n - 2 - i, cost: 1 })
        \\    relax = |d| List.fold(edges, d, |acc, e| {
        \\        via = (List.get(acc, e.to) ?? 1000) + e.cost
        \\        if via < (List.get(acc, e.from) ?? 1000) {
        \\            List.set(acc, e.from, via) ?? crash("relax: out of range")
        \\        } else { acc }
        \\    })
        \\    start = List.set(List.repeat(1000, n), 0, 0) ?? crash("start")
        \\    var $d = start
        \\    var $next = relax(start)
        \\    var $passes = 1
        \\    while $next != $d {
        \\        $d = $next
        \\        $next = relax($d)
        \\        $passes = $passes + 1
        \\    }
        \\    "passes ${U64.to_str($passes)}: ${Str.join_with(List.map($d, I64.to_str), " ")}"
        \\}
        \\main = answer(10)
        ,
        .expected = .{ .inspect_str = "\"passes 10: 0 1 2 3 4 5 6 7 8 9\"" },
    },
    .{
        .name = "issue 11632: annotated Try parser keeps its listed tags",
        .source_kind = .module,
        .source =
        \\parse : Str -> Try([A, B], _)
        \\parse = |json| Json.parse(json)
        \\main = match parse("\"C\"") {
        \\    Ok(_) => False
        \\    Err(_) => True
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11632: single inferred tag still derives",
        .source_kind = .module,
        .source =
        \\main = Ok(Friendly) == Json.parse("\"Friendly\"")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11632: nested inferred encoder row",
        .source_kind = .module,
        .source =
        \\main = {
        \\    value = { tags: [A] }
        \\    encoded = Json.to_str(value)
        \\    all_a = List.all(value.tags, |tag| match tag {
        \\        A => True
        \\        B => False
        \\    })
        \\    encoded == "{\"tags\":[\"A\"]}" and all_a
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11632: parser branch order A then B",
        .source_kind = .module,
        .source =
        \\run = |json| {
        \\    w = Json.parse(json)
        \\    match w {
        \\        Ok(A(s)) => s == ""
        \\        Ok(B) => True
        \\        Err(_) => False
        \\    }
        \\}
        \\main = run("\"B\"") and run("{\"A\":\"\"}")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11632: parser branch order B then A",
        .source_kind = .module,
        .source =
        \\run = |json| {
        \\    w = Json.parse(json)
        \\    match w {
        \\        Ok(B) => True
        \\        Ok(A(s)) => s == ""
        \\        Err(_) => False
        \\    }
        \\}
        \\main = run("\"B\"") and run("{\"A\":\"\"}")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11632: encoder before later match",
        .source_kind = .module,
        .source =
        \\main = {
        \\    v = if 1 == 1 A else B
        \\    s = Json.to_str(v)
        \\    extra = match v {
        \\        A => 1
        \\        B => 2
        \\        C => 3
        \\    }
        \\    s == "\"A\"" and extra == 1
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11632: fresh caller openness remains inferred",
        .source_kind = .module,
        .source =
        \\make : {} -> [A, B]
        \\make = |_| A
        \\main = {
        \\    value = make({})
        \\    encoded = Json.to_str(value)
        \\    match value {
        \\        A => encoded == "\"A\""
        \\        B => False
        \\        C => False
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11377: nested nominal alias applications retain outer parameters",
        .source_kind = .module,
        .source =
        \\Cell(a) : [Live(a)]
        \\Index(k, v) := [Node(k, v)]
        \\Store(a) : { fixed : Index(Str, U64), cells : Index(U64, Cell(a)) }
        \\Rows(a) := [Rows(Store(a))].{
        \\    make : a -> Rows(a)
        \\    make = |item| Rows({ fixed: Node("fixed", 7), cells: Node(1, Live(item)) })
        \\    first : Rows(a) -> a
        \\    first = |Rows(store)| match store.cells { Node(_, Live(item)) => item }
        \\}
        \\main = (Rows.first(Rows.make("kept")), Rows.first(Rows.make(42.U64)))
        ,
        .expected = .{ .inspect_str = "(\"kept\", 42)" },
    },
    .{
        .name = "issue 11377: recursive annotated output row closes in body scheme",
        .source_kind = .module,
        .source =
        \\Cell(a) : [Live(a)]
        \\loop : a, U64 -> { cell : Cell(a) }
        \\loop = |x, n| if n == 0 { { cell: Live(x) } } else { loop(x, n - 1) }
        \\main = match loop("kept", 2).cell { Live(x) => x }
        ,
        .expected = .{ .inspect_str = "\"kept\"" },
    },
    .{
        .name = "issue 11377: local recursive annotated output row closes in body scheme",
        .source_kind = .module,
        .source =
        \\Cell(a) : [Live(a)]
        \\main = {
        \\    loop : Str, U64 -> { cell : Cell(Str) }
        \\    loop = |x, n| if n == 0 { { cell: Live(x) } } else { loop(x, n - 1) }
        \\    match loop("kept", 2).cell { Live(x) => x }
        \\}
        ,
        .expected = .{ .inspect_str = "\"kept\"" },
    },
    .{
        .name = "issue 11377: recursive annotated dispatch preserves evidence correspondence",
        .source_kind = .module,
        .source =
        \\Cell(a) : [Live(a)]
        \\loop : a, U64 -> { cell : Cell(a) }
        \\    where [a.is_eq : a, a -> Bool]
        \\loop = |x, n| if n == 0 and x.is_eq(x) { { cell: Live(x) } } else { loop(x, n - 1) }
        \\main = match loop("kept", 2).cell { Live(x) => x }
        ,
        .expected = .{ .inspect_str = "\"kept\"" },
    },
    .{
        .name = "issue 11377: checked generic nominal collection construction rejects a duplicate key",
        .source_kind = .module,
        .source = issue11377GenericNominalCollectionSource,
        .expected = .{ .inspect_str = "\"same\"" },
    },
    .{
        .name = "issue 11626: different tags keep independent return rows",
        .source_kind = .module,
        .source = @import("issue_11626_source.zig").source ++ "\nmain = (stats_page(\"\"), lead_page(\"\"), stats_page(\"ok\"), lead_page(\"ok\"))\n",
        .expected = .{ .inspect_str = "(Err(NotFound(IndexStats)), Err(NotFound(LeadMissing)), Ok(\"stats\"), Ok(\"lead\"))" },
    },
    .{
        .name = "issue 11626: different base types keep independent return rows",
        .source_kind = .module,
        .source = @import("issue_11626_source.zig").source ++ "\nmain = (text_page(\"\"), number_page(\"\"), text_page(\"ok\"), number_page(\"ok\"))\n",
        .expected = .{ .inspect_str = "(Err(NotFound(\"owned error payload longer than an inline string\")), Err(NotFound(7)), Ok(\"text\"), Ok(\"number\"))" },
    },
    .{
        .name = "issue 11626: higher order calls keep independent return rows",
        .source_kind = .module,
        .source = @import("issue_11626_source.zig").source ++ "\nmain = (run(\"\", stats_page), run(\"\", lead_page), run(\"ok\", stats_page), run(\"ok\", lead_page))\n",
        .expected = .{ .inspect_str = "(Err(NotFound(IndexStats)), Err(NotFound(LeadMissing)), Ok(\"stats\"), Ok(\"lead\"))" },
    },
    // A constant whose rows a program's joins widened is stored at its
    // declared rows, so its image is written at the declared layout, each tag
    // at its variant of the same name (design.md "Stored Images").
    .{
        .name = "issue 11626: a constant of joined rows is stored at its declared rows",
        .source_kind = .module,
        .source = @import("issue_11626_source.zig").source ++
            \\
            \\pair : (Try(Str, [NotFound([IndexStats])]), Try(Str, [NotFound([LeadMissing])]))
            \\pair = (stats_page(""), lead_page(""))
            \\
            \\main = pair
            \\
        ,
        .expected = .{ .inspect_str = "(Err(NotFound(IndexStats)), Err(NotFound(LeadMissing)))" },
    },
    .{
        .name = "issue 11626: joined rows in a record's list are stored at their declared rows",
        .source_kind = .module,
        .source = @import("issue_11626_source.zig").source ++
            \\
            \\pages : { results : List(Try(Str, [NotFound([IndexStats])])), lead : Try(Str, [NotFound([LeadMissing])]) }
            \\pages = { results: [stats_page(""), stats_page("ok"), stats_page("")], lead: lead_page("") }
            \\
            \\main = pages
            \\
        ,
        .expected = .{ .inspect_str = "{ lead: Err(NotFound(LeadMissing)), results: [Err(NotFound(IndexStats)), Ok(\"stats\"), Err(NotFound(IndexStats))] }" },
    },
    .{
        .name = "issue 11626: joined rows in a boxed record are stored at their declared rows",
        .source_kind = .module,
        .source = @import("issue_11626_source.zig").source ++
            \\
            \\boxed : Box({ stats : Try(Str, [NotFound([IndexStats])]), lead : Try(Str, [NotFound([LeadMissing])]) })
            \\boxed = Box.box({ stats: stats_page(""), lead: lead_page("") })
            \\
            \\main = Box.unbox(boxed)
            \\
        ,
        .expected = .{ .inspect_str = "{ lead: Err(NotFound(LeadMissing)), stats: Err(NotFound(IndexStats)) }" },
    },
    .{
        .name = "issue 11626: composed returns carry captured callable payloads",
        .source_kind = .module,
        .source =
        \\find = |text, what| if text == "" Err(NotFound(what)) else Ok(text)
        \\respond = |text| Ok(|{}| text)
        \\stats_page = |text| {
        \\    _ = find(text, IndexStats)?
        \\    respond(text)
        \\}
        \\lead_page = |text| {
        \\    _ = find(text, LeadMissing)?
        \\    respond(text)
        \\}
        \\call = |result| match result {
        \\    Ok(f) => f({})
        \\    Err(_) => "missing"
        \\}
        \\main = (call(stats_page("owned stats response longer than an inline string")), call(lead_page("owned lead response longer than an inline string")))
        ,
        .expected = .{ .inspect_str = "(\"owned stats response longer than an inline string\", \"owned lead response longer than an inline string\")" },
    },
    .{
        .name = "issue 11470: imported polymorphic error composition preserves shared tails",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Lookup",
            .source = "Lookup := [].{ call = show }\n" ++ @import("issue_11470_source.zig").source,
        }},
        .source =
        \\import Lookup
        \\main = (
        \\    Lookup.call(|_| Ok(21.U64)),
        \\    Lookup.call(|key| if key == 0 { Ok(1.U64) } else { Err(QueryFailed("owned imported error payload")) }),
        \\)
        ,
        .expected = .{ .inspect_str = "(Ok(42), Err(Wrapped(QueryFailed(\"owned imported error payload\"))))" },
    },
    .{
        .name = "issue 11470: bare and wrapped shared tagged errors preserve values",
        .source_kind = .module,
        .source = @import("issue_11470_source.zig").source ++
            "\nmain = (run(0), run(1), run(2), run(3), run(4))\n",
        .expected = .{ .inspect_str = "(40, 1, 2, 3, 4)" },
    },
    .{
        .name = "issue 11471: generic alias chains preserve parser and encoder element types",
        .source_kind = .module,
        .source =
        \\Item(a) : { uri : a }
        \\Entry : Item(Str)
        \\Envelope : { items : List(Entry) }
        \\roundtrip : Str -> (U64, Str)
        \\roundtrip = |json| {
        \\    parsed : Try(Envelope, _)
        \\    parsed = Json.parse(json)
        \\    match parsed {
        \\        Ok(record) => (record.items.len(), Json.to_str(record))
        \\        Err(_) => (0, "failed")
        \\    }
        \\}
        \\main = roundtrip("{\"items\":[{\"uri\":\"a\"}]}")
        ,
        .expected = .{ .inspect_str = "(1, \"{\\\"items\\\":[{\\\"uri\\\":\\\"a\\\"}]}\")" },
    },
    .{
        .name = "issue 11471: primitive alias list elements retain their parser",
        .source_kind = .module,
        .source =
        \\Item : U64
        \\count : Str -> U64
        \\count = |json| {
        \\    parsed : Try({ items : List(Item) }, _)
        \\    parsed = Json.parse(json)
        \\    match parsed {
        \\        Ok(record) => record.items.len()
        \\        Err(_) => 0
        \\    }
        \\}
        \\main = count("{\"items\":[1,2]}")
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "issue 11471: captured aliases preserve distinct nominal method dispatch",
        .source_kind = .module,
        .source =
        \\First := { value : U64 }.{
        \\    score : First -> U64
        \\    score = |x| x.value + 1
        \\}
        \\Second := { value : U64 }.{
        \\    score : Second -> U64
        \\    score = |x| x.value + 2
        \\}
        \\A : First
        \\B : Second
        \\capture : A, B -> ({} -> U64)
        \\capture = |a, b| |{}| a.score() + b.score()
        \\saved = capture(First.{ value: 10 }, Second.{ value: 10 })
        \\main = saved({})
        ,
        .expected = .{ .inspect_str = "23" },
    },
    .{
        .name = "issue 11471: alias over a recursive nominal preserves recursion and values",
        .source_kind = .module,
        .source =
        \\Chain := [End, Next(Str, Chain)]
        \\Link : Chain
        \\length : Link -> U64
        \\length = |link| match link {
        \\    End => 0
        \\    Next(_, rest) => 1 + length(rest)
        \\}
        \\stored : Link
        \\stored = Chain.Next("a", Chain.Next("b", Chain.End))
        \\main = length(stored)
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "issue 11471: a length method call on a parsed list field of an aliased element type",
        .source_kind = .module,
        .source =
        \\Item : { uri : Str }
        \\count : Str -> U64
        \\count = |json| {
        \\    parsed : Try({ items : List(Item) }, _)
        \\    parsed = Json.parse(json)
        \\    match parsed {
        \\        Ok(record) => record.items.len()
        \\        Err(_) => 0
        \\    }
        \\}
        \\main : U64
        \\main = count("{\"items\":[{\"uri\":\"a\"}]}")
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "issue 11376: packed record constants preserve field order and mixed widths",
        .source_kind = .module,
        .source =
        \\xs = List.repeat({ a: 3.U8, b: 287454020.U32, c: (-7.I16, 2.5.F32) }, 2)
        \\main = xs
        ,
        .expected = .{ .inspect_str = "[{ a: 3, b: 287454020, c: (-7, 2.5) }, { a: 3, b: 287454020, c: (-7, 2.5) }]" },
    },
    .{
        // A compile-time list of copies that an in-place write consumes is
        // built fresh by a seed append and a range fill; every copy and the
        // length must match the static table it replaces.
        .name = "consumed compile-time list of copies is filled, not looped",
        .source_kind = .module,
        .source =
        \\table : List(U16)
        \\table = List.repeat(513, 100)
        \\main = {
        \\    written = table.set(99, 7) ?? []
        \\    (written.len(), written.get(0), written.get(50), written.get(98), written.get(99), written.count_if(|x| x == 513))
        \\}
        ,
        .expected = .{ .inspect_str = "(100, Ok(513), Ok(513), Ok(513), Ok(7), 99)" },
    },
    .{
        // A single copy is the seed alone.
        .name = "consumed compile-time list of one copy is the seed append alone",
        .source_kind = .module,
        .source =
        \\table : List(U64)
        \\table = List.repeat(9, 1)
        \\main = table.set(0, 4) ?? []
        ,
        .expected = .{ .inspect_str = "[4]" },
    },
    .{
        .name = "issue 11376: packed nominal constants preserve copy-on-write sharing",
        .source_kind = .module,
        .source =
        \\Pair := { a: U8, z: U64 }
        \\xs = List.repeat(Pair.{ a: 3, z: 42 }, 2)
        \\ys = xs.set(0, Pair.{ a: 9, z: 77 }) ?? []
        \\main = (xs.map(|p| (p.a, p.z)), ys.map(|p| (p.a, p.z)))
        ,
        .expected = .{ .inspect_str = "([(3, 42), (3, 42)], [(9, 77), (3, 42)])" },
    },
    .{
        .name = "issue 11376: packed empty and zero-sized product lists retain item counts",
        .source_kind = .module,
        .source =
        \\empty = List.repeat({ a: 3.U8, b: 9.U64 }, 0)
        \\units = List.repeat({ a: {}, b: ({}, {}) }, 7)
        \\main = (empty.len(), units.len(), units.get(6))
        ,
        .expected = .{ .inspect_str = "(0, 7, Ok({ a: {}, b: ({}, {}) }))" },
    },
    .{
        .name = "issue 11376: packed nominal products omit declared padding",
        .source_kind = .module,
        .source =
        \\Padded := { z : U16, _ : Str, a : U8, b : U32 }
        \\xs = List.repeat(Padded.{ z: 513, a: 7, b: 287454020 }, 2)
        \\main = xs.map(|x| (x.a, x.b, x.z))
        ,
        .expected = .{ .inspect_str = "[(7, 287454020, 513), (7, 287454020, 513)]" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11317
        // Each alternative supplies the arm's captured local.
        .name = "issue 11317: closure captures an or-pattern binding",
        .source_kind = .module,
        .source =
        \\get : [A(U64), B(U64)] -> U64
        \\get = |v| match v {
        \\    A(n) | B(n) => (|| n)()
        \\}
        \\main = (get(A(1)), get(B(2)))
        ,
        .expected = .{ .inspect_str = "(1, 2)" },
    },
    .{
        // Each interpolated part lowers to its own generated step body. The
        // parts share one owner, one evidence vector, and one Monotype type,
        // so only the producer's generated-body key tells them apart; merging
        // two of them would repeat or drop a part here.
        .name = "issue 11438: every part of a multi-part interpolation keeps its own generated step",
        .source_kind = .module,
        .source =
        \\label : Str, Str, Str -> Str
        \\label = |a, b, c| "${a}-${b}-${c}/${c}${b}${a}"
        \\fields : { first : Str, second : Str } -> Str
        \\fields = |r| "${r.first}|${r.second}"
        \\main = (label("x", "y", "z"), fields({ first: "p", second: "q" }))
        ,
        .expected = .{ .inspect_str = "(\"x-y-z/zyx\", \"p|q\")" },
    },
    .{
        .name = "issue 11317: or-pattern capture in a mapped string interpolation",
        .source_kind = .module,
        .source =
        \\describe : [A(U64), B(U64)] -> Str
        \\describe = |v| match v {
        \\    A(n) | B(n) => ["x", "y"].map(|s| "${n.to_str()}${s}") |> Str.join_with(",")
        \\}
        \\main = (describe(A(1)), describe(B(2)))
        ,
        .expected = .{ .inspect_str = "(\"1x,1y\", \"2x,2y\")" },
    },
    .{
        .name = "issue 11317: or-pattern capture when the representative alternative is uninhabited",
        .source_kind = .module,
        .source =
        \\get : [A([], U64), B(U64)] -> U64
        \\get = |v| match v {
        \\    A(_, n) | B(n) => (|| n)()
        \\}
        \\main = get(B(2))
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "issue 11317: returned closure preserves reordered or-pattern captures",
        .source_kind = .module,
        .source =
        \\make : [A(U64, U64), B(U64, U64)] -> ({} -> (U64, U64))
        \\make = |v| match v {
        \\    A(x, y) | B(y, x) => |{}| (x, y)
        \\}
        \\main = (make(A(1, 2))({}), make(B(3, 4))({}))
        ,
        .expected = .{ .inspect_str = "((1, 2), (4, 3))" },
    },
    .{
        .name = "issue 11317: stored nested or-pattern closures retain separate generic captures",
        .source_kind = .module,
        .source =
        \\make = |v| match v {
        \\    A(n) | B(n) => |{}| {
        \\        inner = |{}| n
        \\        inner({})
        \\    }
        \\}
        \\first = make(A("first"))
        \\second = make(B("second"))
        \\third = make(B(["third"]))
        \\main = (first({}), second({}), third({}))
        ,
        .expected = .{ .inspect_str = "(\"first\", \"second\", [\"third\"])" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11316
        .name = "issue 11316: compile-time loop preserves checked set with the same list as fallback",
        .source_kind = .module,
        .source =
        \\build : List(U64) -> List(U64)
        \\build = |steps| {
        \\    var $acc = []
        \\    for n in steps {
        \\        $acc = $acc.append(n)
        \\        $acc = $acc.set(0, n) ?? $acc
        \\    }
        \\    $acc
        \\}
        \\
        \\program : List(U64)
        \\program = build([1, 2, 3])
        \\main = program
        ,
        .expected = .{ .inspect_str = "[3, 2, 3]" },
    },
    .{
        .name = "issue 11316: compile-time checked set inside a match preserves appended elements",
        .source_kind = .module,
        .source =
        \\Step := [Push(U64), Mark]
        \\build : List(Step), List(U64) -> List(U64)
        \\build = |steps, acc0| {
        \\    var $acc = acc0
        \\    for s in steps {
        \\        $acc = match s {
        \\            Push(n) => $acc.append(n)
        \\            Mark => {
        \\                w = $acc.append(0).append(7).append(8)
        \\                w.set(0, w.len()) ?? w
        \\            }
        \\        }
        \\    }
        \\    $acc
        \\}
        \\program : List(U64)
        \\program = build([Mark, Push(1), Mark, Push(2)], [])
        \\main = program
        ,
        .expected = .{ .inspect_str = "[7, 7, 8, 1, 0, 7, 8, 2]" },
    },
    .{
        .name = "issue 11316: checked set merges success and fallback across loop iterations",
        .source_kind = .module,
        .source =
        \\build : List(U64) -> List(U64)
        \\build = |steps| {
        \\    var $acc = []
        \\    for n in steps {
        \\        $acc = $acc.append(n)
        \\        index = if n == 2 99 else 0
        \\        $acc = $acc.set(index, n) ?? $acc
        \\    }
        \\    $acc
        \\}
        \\main = build([1, 2, 3])
        ,
        .expected = .{ .inspect_str = "[3, 2, 3]" },
    },
    .{
        .name = "issue 11316: loop entry preserves a retained list with spare capacity",
        .source =
        \\{
        \\    build = |steps, initial| {
        \\        var $acc = initial
        \\        for n in steps {
        \\            $acc = $acc.append(n)
        \\        }
        \\        $acc
        \\    }
        \\    initial = List.reserve([41.U64], 64)
        \\    result = build([1, 2, 3], initial)
        \\    (initial, result)
        \\}
        ,
        .expected = .{ .inspect_str = "([41], [41, 1, 2, 3])" },
    },
    .{
        .name = "issue 11316: mixed carrier definitions preserve a retained list and a slice",
        .source =
        \\{
        \\    build = |steps, other| {
        \\        var $acc = []
        \\        for n in steps {
        \\            $acc = if n == 1 other else $acc.append(n)
        \\        }
        \\        $acc
        \\    }
        \\    other = List.reserve([41.U64], 64)
        \\    full = List.reserve([40.U64, 41, 42], 64)
        \\    slice = full.sublist({ start: 1, len: 1 })
        \\    from_other = build([1, 2, 3], other)
        \\    from_slice = build([1, 2, 3], slice)
        \\    (other, full, slice, from_other, from_slice)
        \\}
        ,
        .expected = .{ .inspect_str = "([41], [40, 41, 42], [41], [41, 2, 3], [41, 2, 3])" },
    },
    .{
        .name = "issue 11235: shared error tails preserve disjoint payloads and the success path",
        .source_kind = .module,
        .source =
        \\f : Try({}, [..a]) -> Try({}, [A(Str), ..a])
        \\f = |x| {
        \\    x?
        \\    Err(A("new"))
        \\}
        \\main = List.map([Err(B("a disjoint payload longer than the inline string capacity")), Ok({})], f)
        ,
        .expected = .{ .inspect_str = "[Err(B(\"a disjoint payload longer than the inline string capacity\")), Err(A(\"new\"))]" },
    },
    .{
        .name = "issue 11235: normalized overlapping error tags retain their runtime payload",
        .source_kind = .module,
        .source =
        \\f : Try({}, [..a]) -> Try({}, [A(Str), ..a])
        \\f = |x| {
        \\    x?
        \\    Err(A("new"))
        \\}
        \\main = match f(Err(A("an overlapping payload longer than the inline string capacity"))) {
        \\    Err(A(text)) => text
        \\    Ok({}) => "unexpected success"
        \\}
        ,
        .expected = .{ .inspect_str = "\"an overlapping payload longer than the inline string capacity\"" },
    },
    .{
        .name = "issue 11235: composed return boundaries preserve wrapped error payloads",
        .source_kind = .module,
        .source =
        \\f : Try({}, [..a]) -> Try({}, [A, ..a])
        \\f = |x| {
        \\    x?
        \\    Err(A)
        \\}
        \\wrap = |x| {
        \\    _ = f(x) ? Wrapped
        \\    Ok({})
        \\}
        \\main = wrap(Err(B("propagated")))
        ,
        .expected = .{ .inspect_str = "Err(Wrapped(B(\"propagated\")))" },
    },
    .{
        .name = "issue 11301: stored record callables forward evidence through nested scopes independently",
        .source_kind = .module,
        .source =
        \\stored = { invoke: outer }
        \\outer = |hooks| {
        \\    _ = hooks.get
        \\    forward = |next| middle(next)
        \\    forward(hooks)
        \\}
        \\middle = |hooks| {
        \\    get = hooks.get
        \\    _ = get("name")
        \\    inner(hooks)
        \\}
        \\inner = |hooks| {
        \\    run = hooks.run
        \\    output = run()?
        \\    _ = output.trim()
        \\    Ok({})
        \\}
        \\main = (
        \\    (stored.invoke)({ run: || Err(CommandNotFound), get: |_name| "x" }),
        \\    (stored.invoke)({ run: || Ok("  found  "), get: |_name| "y" }),
        \\)
        ,
        .expected = .{ .inspect_str = "(Err(CommandNotFound), Ok({}))" },
    },
    .{
        .name = "issue 11217: stored closures retain enclosing callable alias contexts",
        .source_kind = .module,
        .source =
        \\make = |captured| {
        \\    pair = |x| (captured, x)
        \\    alias = pair
        \\    |{}| (alias(1), alias("a"))
        \\}
        \\first = make("capture")
        \\second = make(42)
        \\main = (first({}), second({}))
        ,
        .expected = .{ .inspect_str = "(((\"capture\", 1.0), (\"capture\", \"a\")), ((42.0, 1.0), (42.0, \"a\")))" },
    },
    .{
        .name = "issue 11217: callable alias specializations preserve values and dispatch",
        .source_kind = .module,
        .source =
        \\id = |x| x
        \\equal = |x, y| x == y
        \\main = {
        \\    first = id
        \\    alias = first
        \\    eq = equal
        \\    (alias(1), alias("a"), eq(1, 2), eq("a", "a"))
        \\}
        ,
        .expected = .{ .inspect_str = "(1.0, \"a\", False, True)" },
    },
    .{
        .name = "issue 11217: callable aliases preserve shared captured values",
        .source_kind = .module,
        .source =
        \\make = |captured| {
        \\    pair = |x| (captured, x)
        \\    alias = pair
        \\    (alias(1), alias("a"))
        \\}
        \\main = (make("capture"), make(42))
        ,
        .expected = .{ .inspect_str = "(((\"capture\", 1.0), (\"capture\", \"a\")), ((42.0, 1.0), (42.0, \"a\")))" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/12009
        .name = "issue 12009: a Try whose caller match tag reachability folded hands its record fields on",
        .source =
        \\{
        \\    step : List(U16), List(U16), U64 -> Try({ a : List(U16), b : List(U16) }, [Bug])
        \\    step = |a, b0, i| {
        \\        if i > 100 {
        \\            return Ok({ a, b: b0 })
        \\        } else {
        \\        }
        \\        var $b = b0
        \\        var $j = 0.U64
        \\        while $j < i {
        \\            $b = match List.set($b, $j, $j.to_u16_wrap()) {
        \\                Ok(next) => next
        \\                Err(_) => crash "unreachable"
        \\            }
        \\            $j = $j + 1
        \\        }
        \\        Ok({ a, b: $b })
        \\    }
        \\
        \\    var $a = List.repeat(0.U16, 8)
        \\    var $b = List.repeat(0.U16, 8)
        \\    var $i = 0.U64
        \\    while $i < 8 {
        \\        pair = match step($a, $b, $i) {
        \\            Ok(p) => p
        \\            Err(_) => crash "step"
        \\        }
        \\        $a = List.set(pair.a, $i, 2) ?? pair.a
        \\        $b = pair.b
        \\        $i = $i + 1
        \\    }
        \\    ($a.fold(0.U64, |acc, x| acc + x.to_u64()) + $b.fold(0.U64, |acc, x| acc + x.to_u64())).to_str()
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "37", .max_allocations = 2, .optimized = true } },
    },
    .{
        .name = "issue 12009: a single-tag union returned from a call hands its record fields on",
        .source =
        \\{
        \\    step : List(U16), List(U16), U64 -> [Pair({ a : List(U16), b : List(U16) })]
        \\    step = |a, b0, i| {
        \\        if i > 100 {
        \\            return Pair({ a, b: b0 })
        \\        } else {
        \\        }
        \\        Pair({ a, b: List.set(b0, i, i.to_u16_wrap()) ?? b0 })
        \\    }
        \\
        \\    var $a = List.repeat(0.U16, 8)
        \\    var $b = List.repeat(0.U16, 8)
        \\    var $i = 0.U64
        \\    while $i < 8 {
        \\        pair = match step($a, $b, $i) {
        \\            Pair(p) => p
        \\        }
        \\        $a = List.set(pair.a, $i, 2) ?? pair.a
        \\        $b = pair.b
        \\        $i = $i + 1
        \\    }
        \\    ($a.fold(0.U64, |acc, x| acc + x.to_u64()) + $b.fold(0.U64, |acc, x| acc + x.to_u64())).to_str()
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "44", .max_allocations = 2, .optimized = true } },
    },
    .{
        .name = "issue 10703: loop var aliasing an argument leaves argument reads loop-invariant",
        .source = issue10703LineLayoutSource,
        .expected = .{ .allocations_at_most = .{ .output = "820", .max_allocations = 32, .optimized = true } },
    },
    .{
        .name = "issue 10703: two loop vars seeded from one variable keep its reads intact",
        .source = issue10703DualAliasSource,
        .expected = .{ .allocations_at_most = .{ .output = "26", .max_allocations = 4, .optimized = true } },
    },
    .{
        .name = "issue 9658: scanner loop with merging mutable Str alias groups certifies and evaluates",
        .source_kind = .module,
        .source = issue9658ScannerSource,
        .expected = .{ .inspect_str = "\"kkkkkkkk\"" },
    },
    .{
        .name = "issue 806: large aggregate evaluates across interpreter dev wasm and llvm",
        .source_kind = .module,
        .source = issue806LargeAggregateSource,
        .expected = .{ .inspect_str = "4096" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9796
        // Two passing top-level expects that both instantiate a parser result
        // alias through a type module must finalize independently without
        // corrupting the checked data consumed by the next expect root.
        .name = "issue 9796: multiple parser expects with forward alias both finalize",
        .source_kind = .module,
        .source =
        \\Parser(input, a) :: { fun : input -> Parser.ParseResult(input, a) }.{
        \\    ParseResult(input, a) : Try({ val : a, input : input }, [ParsingFailure(Str)])
        \\
        \\    build_primitive_parser : (input -> ParseResult(input, a)) -> Parser(input, a)
        \\    build_primitive_parser = |fun| { { fun } }
        \\
        \\    parse_partial : Parser(input, a), input -> ParseResult(input, a)
        \\    parse_partial = |{ fun }, input| {
        \\        fun(input)
        \\    }
        \\
        \\    chomp_until : a -> Parser(List(a), List(a)) where [a.is_eq : a, a -> Bool]
        \\    chomp_until = |char| {
        \\        build_primitive_parser(
        \\            |input| {
        \\                match input.find_first_index(|x| { x == char }) {
        \\                    Ok(index) => {
        \\                        val = input.sublist({ start: 0, len: index })
        \\                        Ok({ val, input: input.drop_first(index) })
        \\                    }
        \\                    Err(_) => Err(ParsingFailure("character not found"))
        \\                }
        \\            }
        \\        )
        \\    }
        \\}
        \\
        \\expect {
        \\    input = "# H\nR".to_utf8()
        \\    result = Parser.parse_partial(Parser.chomp_until('\n'), input)
        \\    result == Ok({ val: ['#', ' ', 'H'], input: ['\n', 'R'] })
        \\}
        \\
        \\expect {
        \\    match Parser.parse_partial(Parser.chomp_until('\n'), []) {
        \\        Ok(_) => Bool.False
        \\        Err(ParsingFailure(_)) => Bool.True
        \\    }
        \\}
        \\
        \\main : U8
        \\main = 0
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9686
        // A type alias (`Score : U64`) defined in an imported type module is used
        // as a List element type. The comparator passed to List.sort_with desugars
        // `a < b`/`a > b` to is_lt/is_gt static dispatches on `Score`. Across the
        // module boundary the alias must be unwrapped to its U64 backing for static
        // dispatch; otherwise the comparator fails to resolve / selects the wrong
        // target and the list is not sorted (the issue's wrong `[70, 75, 40]`).
        // Inline (single module) the alias collapses to U64 and sorts correctly.
        // Correct top-3 descending of the input is [100, 90, 75].
        .name = "issue 9686: imported type-module alias element sorts correctly",
        .source_kind = .module,
        .imports = &.{.{
            .name = "HighScores",
            .source =
            \\HighScores :: {}.{
            \\    Score : U64
            \\
            \\    personal_top_three : List(Score) -> List(Score)
            \\    personal_top_three = |scores| {
            \\        (scores |> sort_desc()).take_first(3)
            \\    }
            \\}
            \\
            \\sort_desc = |list| {
            \\    list.sort_with(
            \\        |a, b| if a < b {
            \\            After
            \\        } else if a > b {
            \\            Before
            \\        } else {
            \\            Same
            \\        },
            \\    )
            \\}
            ,
        }},
        .source =
        \\import HighScores
        \\
        \\main = HighScores.personal_top_three([10, 30, 90, 30, 100, 20, 10, 0, 30, 40, 40, 75, 70])
        ,
        .expected = .{ .inspect_str = "[100, 90, 75]" },
    },
    .{
        .name = "issue 8949: wasm evaluates to_str after boxed closure allocation",
        .source_kind = .module,
        .source =
        \\State : { count : I64 }
        \\
        \\main = {
        \\    initialState : State
        \\    initialState = { count: 42 }
        \\    _updater = Box.box(|state| { count: state.count + 1 })
        \\    countStr = initialState.count.to_str()
        \\
        \\    "Count: ${countStr}"
        \\}
        ,
        .expected = .{ .inspect_str = "\"Count: 42\"" },
    },
    .{
        .name = "issue 9389: non-existent list method reports a problem instead of crashing",
        .source_kind = .module,
        .source =
        \\Min :: [].{
        \\    foo : List(a) -> List(a)
        \\    foo = |list| list.reverse()
        \\}
        \\
        \\main = Min.foo([0])
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "issue 9390: var initialized from polymorphic list.len reads back as U64",
        .source_kind = .module,
        .source =
        \\foo : List(a) -> U64
        \\foo = |list| {
        \\    var $idx = list.len()
        \\    $idx
        \\}
        \\
        \\main = foo([0])
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "issue 9390: var initialized from polymorphic list.len controls one loop iteration",
        .source_kind = .module,
        .source =
        \\foo : List(a) -> U64
        \\foo = |list| {
        \\    var $idx = list.len()
        \\    var $iterations = 0
        \\    while $idx > 0 {
        \\        $idx = $idx - 1
        \\        $iterations = $iterations + 1
        \\    }
        \\    $iterations
        \\}
        \\
        \\main = foo([0])
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "issue 9391: fractional comparison receiver specializes to F64 argument",
        .source_kind = .module,
        .source =
        \\f : U64 -> F64
        \\f = |_n| 0.001
        \\
        \\main = 0.001 <= f(3)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 9393: greater-than-or-equal on numeric list element terminates",
        .source_kind = .module,
        .source =
        \\uppercase_help : List(I64) -> List(I64)
        \\uppercase_help = |bytes| {
        \\    first = bytes.get(0).ok_or(0)
        \\    if is_lowercase(first) bytes else bytes
        \\}
        \\
        \\is_lowercase = |c| c >= 97
        \\
        \\main = [100] |> uppercase_help
        ,
        .expected = .{ .inspect_str = "[100]" },
    },
    .{
        .name = "issue 9395: List.all static dispatch on list literal terminates",
        .source_kind = .module,
        .source =
        \\bar : U8 -> Bool
        \\bar = |_c| Bool.True
        \\
        \\main = [0].all(bar)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 9395: List.any static dispatch on list literal terminates",
        .source_kind = .module,
        .source =
        \\bar : U8 -> Bool
        \\bar = |_c| Bool.True
        \\
        \\main = [0].any(bar)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 9396: undefined identifier in type-module method body reports a problem",
        .source_kind = .module,
        .source =
        \\Min :: [].{
        \\    foo : U8 -> Bool
        \\    foo = |_bar| U8.is_zero(baz)
        \\}
        \\
        \\main = Min.foo(0)
        ,
        .expected = .{ .problem = {} },
    },
    .{
        // Calling `Foo.inspect(Baz)` leaves the nominal type parameter `a`
        // unconstrained: `Baz` carries no `a`, so the `where [a.inspect : a -> Str]`
        // clause has nothing to bind `a` to. Earlier this panicked in mono
        // specialization ("constrained variable matched multiple checked method
        // owners"). The body never invokes the constraint, so the owner is
        // irrelevant and the call simply evaluates to "ok".
        .name = "issue 9502: static dispatch on no-payload variant of polymorphic nominal evaluates",
        .source_kind = .module,
        .source =
        \\Foo(a) := [Bar(a), Baz].{
        \\    inspect : Foo(a) -> Str where [a.inspect : a -> Str]
        \\    inspect = |_foo| "ok"
        \\}
        \\
        \\main = Foo.inspect(Baz)
        ,
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        // A nominal record whose declared field order ({ id, balance }) differs
        // from alphabetical order ({ balance, id }). It is constructed in the
        // imported module and its fields read in the main module, so an
        // inconsistent cross-module layout would read the wrong bytes.
        .name = "nominal record imported across modules reads correct fields",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Acct",
            .source =
            \\Acct := { id : U8, balance : U32 }.{
            \\    sample : Acct
            \\    sample = { id : 7, balance : 99 }
            \\}
            \\
            ,
        }},
        .source =
        \\import Acct
        \\
        \\describe : Acct -> U32
        \\describe = |{ id, balance }| id.to_u32() * 1000 + balance
        \\
        \\main = describe(Acct.sample)
        ,
        .expected = .{ .inspect_str = "7099" },
    },
    .{
        // A nominal record with unnamed padding fields (mirroring a C struct's
        // explicit padding). Construction provides only the named fields and the
        // padding bytes stay reserved; reading the named fields back must use the
        // offsets that account for the padding (a@0, b@4), not packed offsets.
        .name = "nominal record with unnamed padding reads correct fields",
        .source_kind = .module,
        .source =
        \\Padded := { a : U8, _ : U8, _ : U8, _ : U8, b : U32 }
        \\
        \\sample : Padded
        \\sample = { a : 7, b : 99 }
        \\
        \\describe : Padded -> U32
        \\describe = |{ a, b }| a.to_u32() * 1000 + b
        \\
        \\main = describe(sample)
        ,
        .expected = .{ .inspect_str = "7099" },
    },
    .{
        // An unnamed padding field whose type is refcounted (`Str`). Its bytes
        // are uninitialized garbage and must never be refcounted, compared, or
        // inspected—only its size is reserved. If the padding spacer were
        // treated as a live Str, dropping the value would decref garbage and
        // crash, so this exercises the refcount/equality padding skip on every
        // backend.
        .name = "nominal record with refcounted-typed padding is never refcounted",
        .source_kind = .module,
        .source =
        \\Padded := { a : U8, _ : Str, b : U32 }
        \\
        \\sample : Padded
        \\sample = { a : 7, b : 99 }
        \\
        \\describe : Padded -> U32
        \\describe = |{ a, b }| a.to_u32() * 1000 + b
        \\
        \\main = describe(sample)
        ,
        .expected = .{ .inspect_str = "7099" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9725
        // An anonymous record must work as a Dict key. Dict.insert requires
        // `k.to_hash`, which the checker derives structurally for records (as it
        // already does for `is_eq`). Inserting under a record key then reading it
        // back with an equal record key must round-trip: the structural hash makes
        // both keys land in the same bucket and structural is_eq confirms the match.
        .name = "issue 9725: record as a Dict key round-trips",
        .source_kind = .module,
        .source =
        \\main = Dict.empty().insert({ a: 1, b: 2 }, 99).get({ a: 1, b: 2 })
        ,
        .expected = .{ .inspect_str = "Ok(99.0)" },
    },
    .{
        // A small (SSO) string key exercises the wasm backend's str hashing path
        // (hasher_write_str), which must decode small-string inline storage the
        // same way every other backend does, so cross-backend hashes stay equal
        // and the key round-trips on every backend (incl. wasm).
        .name = "issue 9725: small-string Dict key round-trips",
        .source_kind = .module,
        .source =
        \\main = Dict.empty().insert("ab", 99).get("ab")
        ,
        .expected = .{ .inspect_str = "Ok(99.0)" },
    },
    .{
        // The structural `to_hash` derivation generalizes beyond records: a tuple
        // key must work the same way, hashing each element in order.
        .name = "issue 9725: tuple as a Dict key round-trips",
        .source_kind = .module,
        .source =
        \\main = Dict.empty().insert((1, 2), 99).get((1, 2))
        ,
        .expected = .{ .inspect_str = "Ok(99.0)" },
    },
    .{
        // A record key whose field is itself a structural type (a tuple). The
        // derived `to_hash` must recurse into the nested tuple to hash all of it.
        .name = "issue 9725: record with nested tuple as a Dict key round-trips",
        .source_kind = .module,
        .source =
        \\main = Dict.empty().insert({ pair: (1, 2), tag: 3 }, 99).get({ pair: (1, 2), tag: 3 })
        ,
        .expected = .{ .inspect_str = "Ok(99.0)" },
    },
    .{
        // The structural `to_hash` derivation also covers tag unions: the
        // discriminant is hashed first, then the active variant's payloads. Two
        // tags with payloads exercise both the discriminant and the payload paths.
        .name = "issue 9725: tag-union value as a Dict key round-trips",
        .source_kind = .module,
        .source =
        \\Key : [A(U64), B(U64)]
        \\
        \\main = {
        \\    key_a : Key
        \\    key_a = A(1)
        \\    key_b : Key
        \\    key_b = B(1)
        \\    d = Dict.empty().insert(key_a, 11).insert(key_b, 22)
        \\    d.get(B(1))
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(22.0)" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10049
        // Structural derivation must call a named component's exact equality
        // and hash methods instead of inspecting its backing representation.
        .name = "issue 10049: structural containers honor component equality and hash methods",
        .source_kind = .module,
        .source =
        \\main = {
        \\    d1 = Dict.from_list([("Bob", 3.1), ("John", 4.2)])
        \\    d2 = Dict.from_list([("John", 4.2), ("Bob", 3.1)])
        \\    records_equal = { owes: d1 } == { owes: d2 }
        \\    tuples_equal = (d1, 0) == (d2, 0)
        \\    tags_equal = Owes(d1) == Owes(d2)
        \\    lists_equal = [d1] == [d2]
        \\    sets_equal = { items: Set.from_list([1, 2]) } == { items: Set.from_list([2, 1]) }
        \\    hash_round_trip = Dict.empty().insert({ owes: d1 }, "found").get({ owes: d2 }) == Ok("found")
        \\    tuple_hash_round_trip = Dict.empty().insert((d1, 0), "found").get((d2, 0)) == Ok("found")
        \\    tag_hash_round_trip = Dict.empty().insert(Owes(d1), "found").get(Owes(d2)) == Ok("found")
        \\    set_hash_round_trip = Dict.empty().insert(Set.from_list([1, 2]), "found").get(Set.from_list([2, 1])) == Ok("found")
        \\
        \\    records_equal and tuples_equal and tags_equal and lists_equal and sets_equal and hash_round_trip and tuple_hash_round_trip and tag_hash_round_trip and set_hash_round_trip
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9783
        // The exact mathematical result is 16129, which does not fit in I8.
        .name = "issue 9783: signed times crashes on overflow",
        .source = "I8.times(I8.highest, I8.highest)",
        .expected = .{ .crash = {} },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9812
        // The exact mathematical result is 128, which does not fit in I8.
        .name = "issue 9812: signed negate crashes on lowest value",
        .source = "I8.negate(I8.lowest)",
        .expected = .{ .crash = {} },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9813
        // The exact mathematical result is 128, which does not fit in I8.
        .name = "issue 9813: signed abs crashes on lowest value",
        .source = "I8.abs(I8.lowest)",
        .expected = .{ .crash = {} },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9814
        // The exact mathematical result is 128, which does not fit in I8.
        .name = "issue 9814: signed div_by crashes on lowest divided by negative one",
        .source = "I8.div_by(I8.lowest, -1)",
        .expected = .{ .crash = {} },
    },
    .{
        // The same signed division edge has a defined remainder of zero.
        .name = "issue 9814: signed rem and mod by negative one return zero",
        .source = "(I8.rem_by(I8.lowest, -1), I8.mod_by(I8.lowest, -1))",
        .expected = .{ .inspect_str = "(0, 0)" },
    },
    .{
        // I128 modulo carries the sign of the divisor: a negative dividend with a
        // positive divisor yields a positive result, never the truncated
        // remainder (-1). Exercises the dev and wasm backends' i128-width paths.
        .name = "i128 mod_by: negative dividend, positive divisor",
        .source = "I128.mod_by(-7, 3)",
        .expected = .{ .inspect_str = "2" },
    },
    .{
        // I128 modulo with a positive dividend and negative divisor yields a
        // negative result (sign of the divisor).
        .name = "i128 mod_by: positive dividend, negative divisor",
        .source = "I128.mod_by(7, -3)",
        .expected = .{ .inspect_str = "-2" },
    },
    .{
        // A dividend larger in magnitude than 64 bits forces the true i128 path.
        // -(2^64 + 1) mod 3 == 1 (truncated remainder -2, adjusted by +3).
        .name = "i128 mod_by: magnitude exceeds 64 bits",
        .source = "I128.mod_by(-18446744073709551617, 3)",
        .expected = .{ .inspect_str = "1" },
    },
    .{
        // Truncated remainder keeps the sign of the dividend on every backend,
        // in contrast to modulo which carries the sign of the divisor.
        .name = "i128 rem_by: negative dividend keeps dividend sign",
        .source = "I128.rem_by(-7, 3)",
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "i128 rem_by: magnitude exceeds 64 bits",
        .source = "I128.rem_by(-18446744073709551617, 3)",
        .expected = .{ .inspect_str = "-2" },
    },
    .{
        // Dec truncated remainder keeps the sign of the dividend. Dec has no
        // mod_by in the language surface, so Dec modulo cannot be exercised
        // end-to-end; this pins the reachable Dec rem path.
        .name = "dec rem_by: negative dividend keeps dividend sign",
        .source = "Dec.rem_by(-7.5, 2.0)",
        .expected = .{ .inspect_str = "-1.5" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10084
        // `item` is bound only through `outer.get`'s return type. The call edge
        // must carry both static-dispatch evidence entries into specialization.
        .name = "issue 10084: constraint-only receiver evidence reaches nested dispatch",
        .source_kind = .module,
        .source =
        \\Inner := [Inner(U64)].{
        \\    get : Inner -> U64
        \\    get = |Inner.Inner(value)| value
        \\}
        \\
        \\Outer := [Outer(Inner)].{
        \\    get : Outer -> Inner
        \\    get = |Outer.Outer(value)| value
        \\}
        \\
        \\nested_get : outer -> result where [outer.get : outer -> item, item.get : item -> result]
        \\nested_get = |outer| outer.get().get()
        \\
        \\main = nested_get(Outer.Outer(Inner.Inner(42)))
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10210
        .name = "issue 10210: Dec division by zero crashes on every executor",
        .source =
        \\{
        \\    f = |a, b| a / b
        \\    f(1.0.Dec, 0.0.Dec)
        \\}
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "issue 10210: Dec truncating division by zero crashes on every executor",
        .source = "Dec.div_trunc_by(1.0, 0.0)",
        .expected = .{ .crash = {} },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10209
        // A concrete-number lambda remains callable directly from its record field.
        .name = "issue 10209: concrete-number function stored in record field remains callable",
        .source =
        \\{
        \\    r = { op: |x| x * 11.I64 }
        \\    (r.op)(4.I64)
        \\}
        ,
        .expected = .{ .inspect_str = "44" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10170
        .name = "issue 10170: List fold can concatenate iterator accumulators",
        .source =
        \\{
        \\    _ = [[].iter()].fold([].iter(), |a, b| a.concat(b))
        \\    {}
        \\}
        ,
        .expected = .{ .inspect_str = "{}" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10067
        // A stored const keeps the exact generated iterator witness. Using the
        // binding must consume that witness without merging it into the public
        // Iter interface.
        .name = "issue 10067: stored iterator witness survives lookup",
        .source_kind = .module,
        .source =
        \\xs = [1.I64].iter()
        \\
        \\main : List(I64)
        \\main = xs.collect()
        ,
        .expected = .{ .inspect_str = "[1]" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10067
        .name = "issue 10067: stored iterator witness survives record field access",
        .source_kind = .module,
        .source =
        \\holder : { it : Iter(I64) }
        \\holder = { it: [1.I64].iter() }
        \\
        \\main : List(I64)
        \\main = holder.it.collect()
        ,
        .expected = .{ .inspect_str = "[1]" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10067
        .name = "issue 10067: stored iterator witness survives tuple item access",
        .source_kind = .module,
        .source =
        \\pair : (Iter(I64), I64)
        \\pair = ([1.I64].iter(), 0.I64)
        \\
        \\main : List(I64)
        \\main = pair.0.collect()
        ,
        .expected = .{ .inspect_str = "[1]" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10301
        .name = "issue 10301: for over an effect-produced runtime list folds correctly",
        .source_kind = .module,
        .source =
        \\produce : U64 -> List(U64)
        \\produce = |n| {
        \\    dbg "produce"
        \\    [n, 2, 3]
        \\}
        \\
        \\main : U64
        \\main = {
        \\    var $sum = 0
        \\    for byte in produce(1) {
        \\        $sum = $sum * 31 + byte
        \\    }
        \\    $sum
        \\}
        ,
        .expected = .{ .inspect_str = "1026" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10317
        .name = "issue 10317: loop-carried reassignment under a branch keeps zero args",
        .source_kind = .module,
        .source =
        \\main : I64
        \\main = {
        \\    var $x = 0
        \\    var $y = 0
        \\    for flag in [Bool.False] {
        \\        $y = if flag {
        \\            $x = 1
        \\            0
        \\        } else {
        \\            0
        \\        }
        \\    }
        \\    $x + $y
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10300
        .name = "issue 10300: integer wrapping arithmetic is expressible",
        .source = "(U8.plus_wrap(U8.highest, 1), U8.minus_wrap(0, 1), U8.times_wrap(128, 2))",
        .expected = .{ .inspect_str = "(0, 255, 0)" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10321
        .name = "issue 10321: generalized from_quote literal supports custom and builtin specializations",
        .source_kind = .module,
        .source =
        \\Bar := [Text(Str), Empty].{
        \\    from_quote : Str -> Try(Bar, [BadQuotedBytes(Str)])
        \\    from_quote = |str| Ok(Text(str))
        \\}
        \\
        \\bar_identity : Bar -> Bar
        \\bar_identity = |bar| bar
        \\
        \\str_identity : Str -> Str
        \\str_identity = |str| str
        \\
        \\go = |f| f("hello")
        \\
        \\main = (go(bar_identity), go(str_identity))
        ,
        .expected = .{ .inspect_str = "(Text(\"hello\"), \"hello\")" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10321
        .name = "issue 10321: from_quote survives a function stored in a record",
        .source_kind = .module,
        .source =
        \\Bar := [Text(Str), Empty].{
        \\    from_quote : Str -> Try(Bar, [BadQuotedBytes(Str)])
        \\    from_quote = |str| Ok(Text(str))
        \\}
        \\
        \\identity : Bar -> Bar
        \\identity = |bar| bar
        \\
        \\hooks = { mk: identity }
        \\
        \\use_hooks = |h| {
        \\    mk = h.mk
        \\    mk("hello")
        \\}
        \\
        \\main = use_hooks(hooks)
        ,
        .expected = .{ .inspect_str = "Text(\"hello\")" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9856
        .name = "issue 9856: crash accepts multiline strings on every backend",
        .source =
        \\{
        \\    crash
        \\        \\This does not
        \\        \\work.
        \\}
        ,
        .expected = .{ .crash = {} },
    },
    .{
        // https://github.com/roc-lang/roc/issues/9856
        .name = "issue 9856: crash evaluates interpolation on every backend",
        .source =
        \\{
        \\    n : I64
        \\    n = 42
        \\    crash "runtime-built crash message long enough for heap storage: ${n.to_str()}"
        \\}
        ,
        .expected = .{ .crash = {} },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10763
        .name = "issue 10763: separate calls instantiate a partial scheme independently",
        .source_kind = .module,
        .source =
        \\mk : {} -> ((() -> val), val -> Try({}, [NotEq, ..])) where [val.is_eq : val, val -> Bool]
        \\mk = |_| |thunk, expected| if thunk() == expected { Ok({}) } else { Err(NotEq) }
        \\
        \\main = {
        \\    check_num = mk({})
        \\    check_str = mk({})
        \\    (check_num(|| 42.U64, 42), check_str(|| "a", "a"), check_str(|| "a", "b"))
        \\}
        ,
        .expected = .{ .inspect_str = "(Ok({}), Ok({}), Err(NotEq))" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10483
        .name = "issue 10483: top-level record destructure binder is callable from another root",
        .source_kind = .module,
        .source =
        \\s : { scale : U64 -> U64, other : U64 }
        \\s = { scale: |x| x * 2, other: 0 }
        \\
        \\{ scale, .. } = s
        \\
        \\main = scale(21)
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/10483
        .name = "issue 10483: top-level destructure preserves callable values nested in data",
        .source_kind = .module,
        .source =
        \\s : { ops : { scale : U64 -> U64 }, other : U64 }
        \\s = { ops: { scale: |x| x * 2 }, other: 0 }
        \\
        \\{ ops, .. } = s
        \\
        \\scale = ops.scale
        \\main = scale(21)
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11060
        .name = "issue 11060: interpolated Str.inspect of a caller-pinned error from a recursive accumulator",
        .source_kind = .module,
        .source =
        \\only_bad = |made|
        \\    made.fold([], |acc, item| match item {
        \\        Bad(bad) => acc.append(bad)
        \\        Good(_) => acc
        \\    })
        \\
        \\make = |start, file|
        \\    match start(file) {
        \\        Ok(handle) => Good(handle)
        \\        Err(e) => Bad("failed: ${Str.inspect(e)}")
        \\    }
        \\
        \\batch = |start, remaining, acc|
        \\    match remaining {
        \\        [] => acc
        \\        [file, .. as rest] => batch(start, rest, acc.append(make(start, file)))
        \\    }
        \\
        \\main = only_bad(batch(|_file| Err(Nope2), ["x"], []))
        ,
        .expected = .{ .inspect_str = "[\"failed: Nope2\"]" },
    },
    .{
        // The interpolation's literal requirement travels around a cycle of
        // two schemes, returning to each at the variables it left with.
        .name = "issue 11060: literal requirement of a mutually recursive accumulator",
        .source_kind = .module,
        .source =
        \\make = |start, file|
        \\    match start(file) {
        \\        Ok(handle) => Good(handle)
        \\        Err(e) => Bad("failed: ${Str.inspect(e)}")
        \\    }
        \\
        \\ping = |start, remaining, acc|
        \\    match remaining {
        \\        [] => acc
        \\        [file, .. as rest] => pong(start, rest, acc.append(make(start, file)))
        \\    }
        \\
        \\pong = |start, remaining, acc|
        \\    match remaining {
        \\        [] => acc
        \\        [file, .. as rest] => ping(start, rest, acc.append(make(start, file)))
        \\    }
        \\
        \\main = ping(|_file| Err(Nope2), ["x", "y"], []).len()
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        // Two annotated schemes calling each other each have variables of
        // their own, so the cycle renames them on every step.
        .name = "issue 11060: literal requirements of mutually recursive annotated schemes",
        .source_kind = .module,
        .source =
        \\ping : a, U64 -> a where [a.plus : a, a -> a]
        \\ping = |x, n| if n == 0 x.plus(x) else pong(x, n - 1)
        \\
        \\pong : b, U64 -> b where [b.plus : b, b -> b]
        \\pong = |y, n| if n == 0 y.plus(y.plus(y)) else ping(y, n - 1)
        \\
        \\label = |s, n| if n == 0 "ping ${s}" else label2(s, n - 1)
        \\label2 = |s, n| if n == 0 "pong ${s}" else label(s, n - 1)
        \\
        \\main = (ping(5.U64, 3), ping(5.U64, 2), label("x", 3))
        ,
        .expected = .{ .inspect_str = "(15, 10, \"pong x\")" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11063
        //
        // `Opt` brings its own `parser_for`, and the record `Opt` wraps has a
        // field that is itself an `Opt`. Deriving the record's parser re-enters
        // the same custom codec (custom -> derived -> custom). Both levels must
        // decode: the outer `Opt(Inner)` from a JSON object and the inner
        // `Opt(Bool)` from JSON `null`.
        .name = "issue 11063: custom codec wrapping a record holding that same custom codec decodes",
        .source_kind = .module,
        .source =
        \\Opt(a) := [
        \\    None,
        \\    Has(a),
        \\].{
        \\    map : Opt(a), (a -> b) -> Opt(b)
        \\    map = |o, f|
        \\        match o {
        \\            Has(a) => Has(f(a))
        \\            None => None
        \\        }
        \\
        \\    with_default : Opt(a), a -> a
        \\    with_default = |o, default|
        \\        match o {
        \\            Has(a) => a
        \\            None => default
        \\        }
        \\
        \\    parser_for : encoding -> (state -> Try({ value : Opt(a), rest : state }, [InvalidJson(Str)]))
        \\        where [
        \\            a.parser_for : encoding -> (state -> Try({ value : a, rest : state }, [InvalidJson(Str)])),
        \\            encoding.parse_null : encoding, state -> Try(state, [InvalidJson(Str)]),
        \\        ]
        \\    parser_for = |encoding| {
        \\        Elem : a
        \\        parse_elem = Elem.parser_for(encoding)
        \\
        \\        |state|
        \\            match encoding.parse_null(state) {
        \\                Ok(rest) => Ok({ value: None, rest })
        \\                Err(InvalidJson(_)) =>
        \\                    match parse_elem(state) {
        \\                        Ok(parsed) => Ok({ value: Has(parsed.value), rest: parsed.rest })
        \\                        Err(InvalidJson(e)) => Err(InvalidJson(e))
        \\                    }
        \\            }
        \\    }
        \\}
        \\
        \\Inner : { label : Str, flag : Opt(Bool) }
        \\Outer : { thing : Opt(Inner) }
        \\
        \\describe : Inner -> Str
        \\describe = |inner|
        \\    Str.concat(inner.label, Opt.with_default(Opt.map(inner.flag, |b| if b "T" else "F"), "null"))
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try(Outer, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"thing\":{\"label\":\"x\",\"flag\":null}}")
        \\    match decoded {
        \\        Ok(m) => Opt.with_default(Opt.map(m.thing, describe), "none")
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"xnull\"" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11094
        //
        // The custom codec delegates through `a.parser_for`. Its `Bool`
        // instantiation must select Bool's scalar parser instead of opening
        // Bool's tag-union runtime representation under the outer contract.
        .name = "issue 11094: custom codec delegating to Bool's parser through its type parameter decodes",
        .source_kind = .module,
        .source =
        \\Wrap(a) := [W(a)].{
        \\    parser_for : encoding -> (state -> Try({ value : Wrap(a), rest : state }, [InvalidJson(Str)]))
        \\        where [
        \\            a.parser_for : encoding -> (state -> Try({ value : a, rest : state }, [InvalidJson(Str)])),
        \\        ]
        \\    parser_for = |encoding| {
        \\        Elem : a
        \\        parse_elem = Elem.parser_for(encoding)
        \\        |state|
        \\            match parse_elem(state) {
        \\                Ok(parsed) => Ok({ value: W(parsed.value), rest: parsed.rest })
        \\                Err(InvalidJson(e)) => Err(InvalidJson(e))
        \\            }
        \\    }
        \\}
        \\
        \\main : Str
        \\main = {
        \\    parsed : Try({ r : Wrap(Bool) }, _)
        \\    parsed = Json.parse("{\"r\":true}")
        \\    match parsed {
        \\        Ok({ r: W(value) }) => if value "yes" else "no"
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"yes\"" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11094
        //
        // The encoder path has the same nominal-subject identity requirement
        // as the parser path above. Delegating through `a.encoder_for` must use
        // Bool's scalar encoder instead of its tag-union representation.
        .name = "issue 11094: custom codec delegating to Bool's encoder through its type parameter encodes",
        .source_kind = .module,
        .source =
        \\Wrap(a) := [W(a)].{
        \\    encoder_for : encoding -> (Wrap(a), state -> Try(state, err))
        \\        where [
        \\            a.encoder_for : encoding -> (a, state -> Try(state, err)),
        \\        ]
        \\    encoder_for = |encoding| {
        \\        Elem : a
        \\        encode_elem = Elem.encoder_for(encoding)
        \\        |W(value), state| encode_elem(value, state)
        \\    }
        \\}
        \\
        \\main : Str
        \\main = {
        \\    wrapped : Wrap(Bool)
        \\    wrapped = W(Bool.True)
        \\    Json.to_str({ r: wrapped })
        \\}
        ,
        .expected = .{ .inspect_str = "\"{\\\"r\\\":true}\"" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11064
        .name = "issue 11064: unannotated imported field reader runs from every match arm calling it",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Bar",
            .source =
            \\Bar := [].{
            \\    header = |request|
            \\        request.headers.find_first(|h| h.name == "x-foo").map_err(|_| NotFound)
            \\}
            ,
        }},
        .source =
        \\import Bar
        \\
        \\main = {
        \\    req = { uri: "/a/b", headers: [{ name: "x-foo", value: "42" }] }
        \\    baz(req, ["a", "b"])
        \\}
        \\
        \\baz = |req, parts|
        \\    match parts {
        \\        ["a", "b"] => foo(req)
        \\        ["a", "b", "c"] => foo(req)
        \\        _ => "no route"
        \\    }
        \\
        \\foo = |req|
        \\    match Bar.header(req) {
        \\        Ok(h) => "found ${h.value}"
        \\        Err(_) => "not found"
        \\    }
        ,
        .expected = .{ .inspect_str = "\"found 42\"" },
    },
    .{
        // The interpolation's result type is reachable only through `acc`'s
        // `append` constraint callable, so `wrap`'s evidence parameter for it
        // is a hidden dispatcher. The annotated call pins it to a user type
        // whose own `from_interpolation` must be selected at that edge.
        .name = "hidden interpolation dispatcher pinned to a custom from_interpolation at the call edge",
        .source_kind = .module,
        .source =
        \\Wrap := [W(Str)].{
        \\    from_interpolation : List(Str) -> Try((Iter(Str) -> Wrap), [InvalidInterpolation(Str)])
        \\    from_interpolation = |segments| Str.from_interpolation(segments).map_ok(|assemble| |values| W(Str.concat("<", Str.concat(assemble(values), ">"))))
        \\
        \\    text : Wrap -> Str
        \\    text = |W(s)| s
        \\}
        \\
        \\wrap = |acc, x| acc.append("v: ${x}")
        \\
        \\main = {
        \\    ws : List(Wrap)
        \\    ws = wrap([], "a")
        \\    Str.join_with(List.map(ws, Wrap.text), ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"<v: a>\"" },
    },
    .{
        // The same hidden dispatcher left unpinned at the call edge takes its
        // checked default (`Str`) there.
        .name = "hidden interpolation dispatcher defaults to Str at an unpinned call edge",
        .source_kind = .module,
        .source =
        \\wrap = |acc, x| acc.append("v: ${x}")
        \\
        \\main = Str.join_with(wrap([], "a"), ",")
        ,
        .expected = .{ .inspect_str = "\"v: a\"" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11099
        // `Tp.send` is unannotated and dispatches a method on its parameter, so
        // its type carries a where-clause. `Tp.effects` stores that closure in
        // an unannotated record, and the importing module reads the field back
        // out and calls it. Calling the closure through the imported record
        // must run `send`, so this evaluates to "hi!".
        .name = "issue 11099: where-clause closure read out of a record in an imported module",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Tp",
            .source =
            \\Tp := [].{
            \\    effects = { send: send }
            \\
            \\    send = |x| x.concat("!")
            \\}
            ,
        }},
        .source =
        \\import Tp
        \\
        \\main = {
        \\    s = Tp.effects.send
        \\    s("hi")
        \\}
        ,
        .expected = .{ .inspect_str = "\"hi!\"" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12609
        // An unannotated inline lambda that dispatches a method on its
        // parameter is stored in an unannotated record. Nothing in `Hooks`
        // pins the parameter's type, so the importing module's request must
        // select `Str.concat`.
        .name = "issue 12609: inline where-clause lambda read out of a record in an imported module",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Hooks",
            .source =
            \\Hooks := [].{
            \\    hooks = { shout: |s| s.concat("!") }
            \\}
            ,
        }},
        .source =
        \\import Hooks
        \\
        \\main = {
        \\    shout = Hooks.hooks.shout
        \\    shout("hi")
        \\}
        ,
        .expected = .{ .inspect_str = "\"hi!\"" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12609
        // The same lambda stored in a tuple and in a list. Each importing use
        // copies the stored function's type, so two uses can request two
        // different receiver types.
        .name = "issue 12609: inline where-clause lambdas in an imported tuple and list run at two types",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Hooks",
            .source =
            \\Hooks := [].{
            \\    pair = (|s| s.concat("!"), 1)
            \\    fns = [|s| s.concat(s)]
            \\}
            ,
        }},
        .source =
        \\import Hooks
        \\
        \\main = {
        \\    (shout, _) = Hooks.pair
        \\    text = match Hooks.fns {
        \\        [twice] => twice("ab")
        \\        _ => ""
        \\    }
        \\    bytes = match Hooks.fns {
        \\        [twice] => twice([1.U8, 2])
        \\        _ => []
        \\    }
        \\    (shout("hi"), text, bytes)
        \\}
        ,
        .expected = .{ .inspect_str = "(\"hi!\", \"abab\", [1, 2, 1, 2])" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12609
        // A lambda that a stored conditional selects has no construction edge
        // of its own, so it owns a callable-derived evidence scope: its
        // requirement on the value's unpinned variable resolves from each
        // importing request.
        .name = "issue 12609: imported lambda a stored conditional selects runs at two types",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Hooks",
            .source =
            \\Hooks := [].{
            \\    flag = Bool.True
            \\    hooks = { dup: if flag |s| s.concat(s) else |s| s }
            \\}
            ,
        }},
        .source =
        \\import Hooks
        \\
        \\main = ((Hooks.hooks.dup)("ab"), (Hooks.hooks.dup)([1.U8]))
        ,
        .expected = .{ .inspect_str = "(\"abab\", [1, 1])" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11170
        // `Str.inspect` of a SIMD vector must render through the vector's
        // `to_inspect` method in `Builtin.roc`, the same string `dbg` prints.
        .name = "issue 11170: Str.inspect of a SIMD vector renders its lanes",
        .source = "U8x16.default().with_lane(1, 1)",
        .expected = .{ .inspect_str = "U8x16(0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)" },
    },
    .{
        .name = "issue 11170: U8x16 inspect preserves lane order and bounds",
        .source = "U8x16.default().with_lane(0, 0).with_lane(15, 255)",
        .expected = .{ .inspect_str = "U8x16(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 255)" },
    },
    .{
        .name = "issue 11170: I8x16 inspect preserves lane order and bounds",
        .source = "I8x16.default().with_lane(0, -128).with_lane(15, 127)",
        .expected = .{ .inspect_str = "I8x16(-128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 127)" },
    },
    .{
        .name = "issue 11170: U16x8 inspect preserves lane order and bounds",
        .source = "U16x8.default().with_lane(0, 0).with_lane(7, 65535)",
        .expected = .{ .inspect_str = "U16x8(0, 0, 0, 0, 0, 0, 0, 65535)" },
    },
    .{
        .name = "issue 11170: I16x8 inspect preserves lane order and bounds",
        .source = "I16x8.default().with_lane(0, -32768).with_lane(7, 32767)",
        .expected = .{ .inspect_str = "I16x8(-32768, 0, 0, 0, 0, 0, 0, 32767)" },
    },
    .{
        .name = "issue 11170: U32x4 inspect preserves lane order and bounds",
        .source = "U32x4.default().with_lane(0, 0).with_lane(3, 4294967295)",
        .expected = .{ .inspect_str = "U32x4(0, 0, 0, 4294967295)" },
    },
    .{
        .name = "issue 11170: I32x4 inspect preserves lane order and bounds",
        .source = "I32x4.default().with_lane(0, -2147483648).with_lane(3, 2147483647)",
        .expected = .{ .inspect_str = "I32x4(-2147483648, 0, 0, 2147483647)" },
    },
    .{
        .name = "issue 11170: U64x2 inspect preserves lane order and bounds",
        .source = "U64x2.default().with_lane(0, 0).with_lane(1, 18446744073709551615)",
        .expected = .{ .inspect_str = "U64x2(0, 18446744073709551615)" },
    },
    .{
        .name = "issue 11170: I64x2 inspect preserves lane order and bounds",
        .source = "I64x2.default().with_lane(0, -9223372036854775808).with_lane(1, 9223372036854775807)",
        .expected = .{ .inspect_str = "I64x2(-9223372036854775808, 9223372036854775807)" },
    },
    .{
        .name = "issue 11170: deferred inspect of nested SIMD values",
        .source_kind = .module,
        .source =
        \\render = |value| Str.inspect(value)
        \\main = render({ vectors: [U64x2.default().with_lane(1, 9)], pair: (I64x2.splat(-1), Some(U32x4.splat(7))) }) == "{ pair: (I64x2(-1, -1), Some(U32x4(7, 7, 7, 7))), vectors: [U64x2(0, 9)] }"
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11170: inspect destructures a nominal SIMD backing",
        .source_kind = .module,
        .source =
        \\Vector := U64x2
        \\main = Vector.(U64x2.default().with_lane(1, 9))
        ,
        .expected = .{ .inspect_str = "U64x2(0, 9)" },
    },
    .{
        .name = "issue 11170: deferred inspect destructures nested nominal SIMD backings",
        .source_kind = .module,
        .source =
        \\Vector := U64x2
        \\Wrapped := Vector
        \\render = |value| Str.inspect(value)
        \\main = render(Wrapped.(Vector.(U64x2.default().with_lane(1, 9)))) == "U64x2(0, 9)"
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11170: nominal custom inspect takes precedence over SIMD backing",
        .source_kind = .module,
        .source =
        \\Vector := U64x2.{
        \\    to_inspect : Vector -> Str
        \\    to_inspect = |_vector| "custom vector"
        \\}
        \\main = Vector.(U64x2.default())
        ,
        .expected = .{ .inspect_str = "custom vector" },
    },
    .{
        .name = "issue 11170: a custom inspect with an unconstrained argument is an inspect override",
        .source_kind = .module,
        .source =
        \\Vector := U64x2.{
        \\    to_inspect = |_vector| "custom vector"
        \\}
        \\main = (Str.inspect(Vector.(U64x2.default())), Vector.to_inspect({}))
        ,
        .expected = .{ .inspect_str = "(\"custom vector\", \"custom vector\")" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11189
        .name = "issue 11189: namespaced comparison helper called from a nested fold_with_index",
        .source_kind = .module,
        .source =
        \\Point : { x : F64, y : F64 }
        \\
        \\Internals := {}.{
        \\    proper = |a, b, c, d| {
        \\        if a.x == b.x and c.y == d.y {
        \\            c.x > a.x.min(b.x) and c.x < a.x.max(b.x) and a.y > c.y.min(d.y) and a.y < c.y.max(d.y)
        \\        } else if a.y == b.y and c.x == d.x {
        \\            a.x > c.x.min(d.x) and a.x < c.x.max(d.x) and c.y > a.y.min(b.y) and c.y < a.y.max(b.y)
        \\        } else if a.x == b.x and c.x == d.x and a.x == c.x {
        \\            a.y.min(b.y) < c.y.max(d.y) and a.y.max(b.y) > c.y.min(d.y)
        \\        } else {
        \\            False
        \\        }
        \\    }
        \\
        \\    simple = |points| points.fold_with_index(
        \\        True,
        \\        |simple, a, i| match points.get(i + 1) {
        \\            Err(_) => simple
        \\            Ok(b) => points.fold_with_index(
        \\                simple,
        \\                |clear, c, j| if j <= i + 1 {
        \\                    clear
        \\                } else {
        \\                    match points.get(j + 1) {
        \\                        Ok(d) => clear and !Internals.proper(a, b, c, d)
        \\                        Err(_) => clear
        \\                    }
        \\                },
        \\            )
        \\        },
        \\    )
        \\}
        \\
        \\valid : List(Point) -> Bool
        \\valid = |points| Internals.simple(points)
        \\
        \\main = valid([])
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "issue 11189: comparison branches execute at independent F64 and F32 specializations",
        .source_kind = .module,
        .source =
        \\Point : { x : F64, y : F64 }
        \\
        \\Internals := {}.{
        \\    proper = |a, b, c, d| {
        \\        if a.x == b.x and c.y == d.y {
        \\            c.x > a.x.min(b.x) and c.x < a.x.max(b.x) and a.y > c.y.min(d.y) and a.y < c.y.max(d.y)
        \\        } else if a.y == b.y and c.x == d.x {
        \\            a.x > c.x.min(d.x) and a.x < c.x.max(d.x) and c.y > a.y.min(b.y) and c.y < a.y.max(b.y)
        \\        } else if a.x == b.x and c.x == d.x and a.x == c.x {
        \\            a.y.min(b.y) < c.y.max(d.y) and a.y.max(b.y) > c.y.min(d.y)
        \\        } else {
        \\            False
        \\        }
        \\    }
        \\
        \\    simple = |points| points.fold_with_index(
        \\        True,
        \\        |simple, a, i| match points.get(i + 1) {
        \\            Err(_) => simple
        \\            Ok(b) => points.fold_with_index(
        \\                simple,
        \\                |clear, c, j| if j <= i + 1 {
        \\                    clear
        \\                } else {
        \\                    match points.get(j + 1) {
        \\                        Ok(d) => clear and !Internals.proper(a, b, c, d)
        \\                        Err(_) => clear
        \\                    }
        \\                },
        \\            )
        \\        },
        \\    )
        \\}
        \\
        \\valid : List(Point) -> Bool
        \\valid = |points| Internals.simple(points)
        \\
        \\valid32 : List({ x : F32, y : F32 }) -> Bool
        \\valid32 = |points| Internals.simple(points)
        \\
        \\main = (
        \\    valid([]),
        \\    valid([{ x: 0, y: 0 }, { x: 0, y: 3 }, { x: 0, y: 1 }, { x: 0, y: 2 }]),
        \\    valid32([{ x: 0, y: 0 }, { x: 0, y: 3 }, { x: 0, y: 1 }, { x: 0, y: 2 }]),
        \\    valid([{ x: 0, y: 0 }, { x: 0, y: 2 }, { x: -1, y: 1 }, { x: 1, y: 1 }]),
        \\    valid([{ x: 0, y: 0 }, { x: 2, y: 0 }, { x: 1, y: -1 }, { x: 1, y: 1 }]),
        \\)
        ,
        .expected = .{ .inspect_str = "(True, False, False, True, True)" },
    },
    .{
        .name = "issue 11189: hidden comparison receivers cross three nested folds",
        .source_kind = .module,
        .source =
        \\Helpers := {}.{
        \\    ordered = |a, b| a.min(b) <= a.max(b)
        \\    run = |xs| xs.fold(True, |ok, a|
        \\        xs.fold(ok, |yes, b|
        \\            xs.fold(yes, |still, _| still and Helpers.ordered(a, b))))
        \\}
        \\
        \\main = {
        \\    xs : List(F64)
        \\    xs = [2, 1]
        \\    ys : List(I64)
        \\    ys = [3, 1]
        \\    (Helpers.run(xs), Helpers.run(ys))
        \\}
        ,
        .expected = .{ .inspect_str = "(True, True)" },
    },
    .{
        .name = "issue 11189: stored functions restore hidden comparison bindings independently",
        .source_kind = .module,
        .source =
        \\Factory := {}.{
        \\    ordered = |a, b| a.min(b) < a.max(b)
        \\    make = |a, b| |{}| Factory.ordered(a, b)
        \\}
        \\
        \\p : {} -> Bool
        \\p = {
        \\    a : F64
        \\    a = 1
        \\    Factory.make(a, 2)
        \\}
        \\
        \\q : {} -> Bool
        \\q = {
        \\    a : I64
        \\    a = 3
        \\    Factory.make(a, 3)
        \\}
        \\
        \\main = (p({}), q({}))
        ,
        .expected = .{ .inspect_str = "(True, False)" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11243
        // A type-module function whose Bool result comes from a method
        // dispatch on an unresolved receiver (`boxes.any(...)`) is called
        // directly as an operand of `==` against a bare tag literal. The
        // comparison must take place at the call's completed result type,
        // the nominal Bool the callee produces, rather than at the anonymous
        // tag union the call site observed; no boxes block the point, so
        // the comparison is true and both points are kept.
        .name = "issue 11243: direct call compared with a bare Bool tag compares at the callee's result type",
        .source_kind = .module,
        .source =
        \\Repro :: {}.{
        \\    point_blocked = |point, boxes| boxes.any(|box| point.x > box.min_x)
        \\
        \\    keep_visible = |start, finish, boxes| if Repro.point_blocked(start, boxes) == False {
        \\        [start, finish]
        \\    } else {
        \\        []
        \\    }
        \\}
        \\
        \\main = Repro.keep_visible({ x: 0, y: 0 }, { x: 1, y: 1 }, []).len()
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11243
        // Reduced from roc-graph-layout's Route module. `portals` is built by
        // mapping over a list whose element type is still open (the input's
        // `group_attachments` is empty, so `get` fixes nothing about its
        // elements), and the same `is_empty` specialization is requested
        // twice on it before its elements are read field by field. The
        // second request must join the first specialization's recorded
        // interface as a fully readable Monotype type instead of tripping
        // over an unresolved cell. No attachments exist, so no portals are
        // produced and the route is the empty polyline.
        .name = "issue 11243: repeated is_empty specialization request on field-copied element records",
        .source_kind = .module,
        .source =
        \\Repro :: {}.{
        \\    route_one = |input| {
        \\        portals = [0].keep_oks(|i| input.group_attachments.get(i)).map(
        \\            |_rule| { point: { x: 0, y: 0 }, outward: { x: 0, y: 1 }, offset: 0.5, leaving: True },
        \\        )
        \\        if portals.is_empty() or portals.is_empty() {
        \\            Polyline([])
        \\        } else {
        \\            Polyline(portals.map(|portal| if portal.leaving {
        \\                portal.point
        \\            } else {
        \\                portal.outward
        \\            }))
        \\        }
        \\    }
        \\}
        \\
        \\main = Repro.route_one({ group_attachments: [] })
        ,
        .expected = .{ .inspect_str = "Polyline([])" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11243
        // Reduced from roc-graph-layout's Route module. The fold closure's
        // record parameter is a dismantle candidate only when its binding is
        // owned, and this emission binds it borrowed. Releasing it at the end
        // of the closure must then release the whole value; a residual
        // field-by-field release is only valid for a container the dismantle
        // plan committed for this emission. The input has no shared ends, so
        // the fold produces the empty list.
        .name = "issue 11243: borrowed owned-only dismantle candidate releases whole",
        .source_kind = .module,
        .source =
        \\Repro :: {}.{
        \\    problems : { graph : { edges : List(U64) }, shared_ends : List({ edges : List(U64) }) } -> List(U64)
        \\    problems = |input| input.shared_ends.fold(
        \\        [],
        \\        |acc, rule| {
        \\            same_end = rule.edges.any(|edge_index| input.graph.edges.first() == input.graph.edges.get(edge_index))
        \\            d = if same_end {
        \\                acc
        \\            } else {
        \\                []
        \\            }
        \\            overlaps = input.shared_ends.any(|other| other.edges == rule.edges)
        \\            if overlaps {
        \\                d
        \\            } else {
        \\                []
        \\            }
        \\        },
        \\    )
        \\}
        \\
        \\main = Repro.problems({ graph: { edges: [] }, shared_ends: [] })
        ,
        .expected = .{ .inspect_str = "[]" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11275
        // A closure captures a record whose non-updated field is refcounted
        // and returns that record either updated (`{ ..model, query }`) or
        // untouched on the two branches of an `if`, while the caller builds a
        // nominal value through a method of a type declared in another module
        // on its error path. The captured record is the captures struct's only
        // refcounted field, so its reads are ownership-complete and both
        // branch reads canonicalize to the one dominating read before the
        // comparison. Dismantle analysis must classify those branch reads by
        // that representative's plan rather than commit a take of the
        // captures struct on a read emitted as the representative's alias;
        // the run produces one effect.
        .name = "issue 11275: closure returning captured record updated or unchanged solves ARC",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Effect",
            .source =
            \\Effect := [Log].{
            \\    log : Str -> Effect
            \\    log = |_message| Log
            \\}
            \\
            ,
        }},
        .source =
        \\import Effect
        \\
        \\Model : { query : Str, items : List(Str) }
        \\
        \\update : Model -> (Model, List(Effect))
        \\update = |model|
        \\    run(
        \\        |body| {
        \\            decoded : Try({ query : Str }, [Bad])
        \\            decoded = if body == "" { Err(Bad) } else { Ok({ query: body }) }
        \\
        \\            match decoded {
        \\                Ok({ query }) =>
        \\                    if query == model.query {
        \\                        Ok(({ ..model, query }, []))
        \\                    } else {
        \\                        Ok((model, []))
        \\                    }
        \\
        \\                Err(Bad) => Err(Bad)
        \\            }
        \\        },
        \\    )
        \\
        \\run : (Str -> Try((Model, List(Effect)), [Bad])) -> (Model, List(Effect))
        \\run = |f|
        \\    match f("") {
        \\        Ok(updated) => updated
        \\        Err(Bad) => ({ query: "", items: [] }, [Effect.log("")])
        \\    }
        \\
        \\main = {
        \\    (_updated, effects) = update({ query: "q", items: [] })
        \\    List.len(effects)
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11424
        // Branch-result selection must retain the enclosing specialization's
        // I64 constraint when constructing the inner stored closures.
        .name = "issue 11424: tag payload lambda returns a tag whose closure differs per branch",
        .source_kind = .module,
        .source =
        \\widget : I64 -> [Dyn(I64 -> [Button(I64 -> I64)])]
        \\widget = |_x| Dyn(|m| if m > 0 { Button(|mm| mm + 1) } else { Button(|mm| mm * 2) })
        \\
        \\main = match widget(0) {
        \\    Dyn(f) =>
        \\        match (f(0), f(1)) {
        \\            (Button(g0), Button(g1)) => g0(3) * 10 + g1(3)
        \\        }
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "issue 11424: match result retains I32 specialization for stored closures",
        .source_kind = .module,
        .source =
        \\widget : I64 -> [Dyn(I32 -> [Button(I32 -> I32)])]
        \\widget = |_x| Dyn(|m| match m {
        \\    0 => Button(|mm| mm * 2)
        \\    _ => Button(|mm| mm + 1)
        \\})
        \\
        \\main = match widget(0) {
        \\    Dyn(f) =>
        \\        match (f(0), f(1)) {
        \\            (Button(g0), Button(g1)) => g0(3) * 10 + g1(3)
        \\        }
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11468
        // An unannotated local closure captures a parameter of its enclosing
        // unannotated function and passes it to a top-level helper whose
        // inferred type carries a `where` constraint (`<`). The enclosing
        // function is called at U64, so the helper's comparison dispatch
        // resolves to U64's `is_lt`.
        .name = "issue 11468: local closure forwards captured value to where-constrained helper",
        .source_kind = .module,
        .source =
        \\lt = |x| x < x
        \\
        \\f = |x| {
        \\    g = || lt(x)
        \\    g()
        \\}
        \\
        \\main = f(1.U64)
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11468
        // The local closure's enclosing function is itself reached through a
        // caller's specialization interface, at two numeric types.
        .name = "issue 11468: callee's local closure forwards captured value to where-constrained helper",
        .source_kind = .module,
        .source =
        \\lt = |x| x < x
        \\
        \\f = |x| {
        \\    g = || lt(x)
        \\    g()
        \\}
        \\
        \\outer = |y| f(y)
        \\
        \\main = (outer(1.U64), outer(2.5.F32))
        ,
        .expected = .{ .inspect_str = "(False, False)" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11468
        // The innermost closure compares values quantified by two different
        // enclosing frames.
        .name = "issue 11468: doubly nested closure compares captures from two enclosing frames",
        .source_kind = .module,
        .source =
        \\lt = |a, b| a < b
        \\
        \\f = |x| {
        \\    g = |y| {
        \\        h = || lt(x, y)
        \\        h()
        \\    }
        \\    g(x)
        \\}
        \\
        \\main = (f(1.U64), f(2.I8))
        ,
        .expected = .{ .inspect_str = "(False, False)" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11468
        // A generalized callable alias of the capturing closure.
        .name = "issue 11468: callable alias of a local closure forwarding a captured value",
        .source_kind = .module,
        .source =
        \\lt = |x| x < x
        \\
        \\f = |x| {
        \\    g = || lt(x)
        \\    k = g
        \\    k()
        \\}
        \\
        \\main = f(1.U64)
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11468
        // The issue's shape: an unannotated selection sort whose local
        // recursive closures compare elements read through unannotated
        // `get` and `swap` helpers, so the element type is only constrained
        // by `<`.
        .name = "issue 11468: unannotated selection sort compares elements through unannotated get and swap helpers",
        .source_kind = .module,
        .source =
        \\get = |list, idx| {
        \\    match list.get(idx) {
        \\        Ok(elem) => elem
        \\        _ => crash "get unreachable"
        \\    }
        \\}
        \\
        \\swap = |list, i, j| {
        \\    match list.swap(i, j) {
        \\        Ok(swapped) => swapped
        \\        _ => crash "swap unreachable"
        \\    }
        \\}
        \\
        \\selection_sort = |list| {
        \\    len = list.len()
        \\
        \\    find_min = |arr, idx, min| {
        \\        if idx >= len {
        \\            return min
        \\        }
        \\
        \\        if get(arr, idx) < get(arr, min) {
        \\            return find_min(arr, idx + 1, idx)
        \\        }
        \\
        \\        find_min(arr, idx + 1, min)
        \\    }
        \\
        \\    aux = |arr, idx| {
        \\        if idx == len {
        \\            return arr
        \\        }
        \\
        \\        minimum = find_min(arr, idx + 1, idx)
        \\        aux(swap(arr, idx, minimum), idx + 1)
        \\    }
        \\
        \\    aux(list, 0)
        \\}
        \\
        \\main = selection_sort([3.U64, 1, 2])
        ,
        .expected = .{ .inspect_str = "[1, 2, 3]" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11463
        // An unannotated (so generalized) helper passes a closure whose body is
        // a record update with no field access to a method call. Specializing
        // the helper at a record with more fields than the updated one must
        // keep the untouched fields and produce "b 1".
        .name = "issue 11463: record update in closure passed through method call in generalized function",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Widget",
            .source =
            \\Widget(a) := { text : Str, on_change : (a, Str -> a) }.{
            \\    new : Str -> Widget(a)
            \\    new = |text| { text, on_change: |state, _| state }
            \\
            \\    on_change : Widget(a), (a, Str -> a) -> Widget(a)
            \\    on_change = |widget, handler| { ..widget, on_change: handler }
            \\
            \\    fire : Widget(a), a, Str -> a
            \\    fire = |widget, state, value| (widget.on_change)(state, value)
            \\}
            \\
            ,
        }},
        .source =
        \\import Widget
        \\
        \\State : { filter : Str, count : U64 }
        \\
        \\field = |text| Widget.new(text).on_change(|current, value| { ..current, filter: value })
        \\
        \\main = {
        \\    state : State
        \\    state = { filter: "a", count: 1 }
        \\    next = field(state.filter).fire(state, "b")
        \\    "${next.filter} ${next.count.to_str()}"
        \\}
        ,
        .expected = .{ .inspect_str = "\"b 1\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11384
        // `Argument` and `Singleton` are distinct aliases with the same record
        // shape, reached through two different `List` fields. Deriving the JSON
        // parser for `ExtensionApi` must decode both lists instead of panicking
        // with "checked generated codec contract had overlapping direct call roles".
        .name = "issue 11384: Json.parse through two same-shaped record aliases in nested lists",
        .source_kind = .module,
        .source =
        \\ExtensionApi : {
        \\    utility_functions : List(UtilityFunction),
        \\    singletons : List(Singleton),
        \\}
        \\
        \\UtilityFunction : {
        \\    arguments : List(Argument),
        \\}
        \\
        \\Argument : {
        \\    name : Str,
        \\    type : Str,
        \\}
        \\
        \\Singleton : {
        \\    name : Str,
        \\    type : Str,
        \\}
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try(ExtensionApi, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"utility_functions\":[{\"arguments\":[{\"name\":\"angle_rad\",\"type\":\"float\"}]}],\"singletons\":[{\"name\":\"Engine\",\"type\":\"EngineType\"}]}")
        \\    match decoded {
        \\        Ok(api) => {
        \\            args = List.join_map(api.utility_functions, |f| List.map(f.arguments, |a| "${a.name}:${a.type}"))
        \\            singles = List.map(api.singletons, |s| "${s.name}:${s.type}")
        \\            Str.join_with(List.concat(args, singles), ",")
        \\        }
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"angle_rad:float,Engine:EngineType\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11384
        // The derived encoder for the same shape reaches `List(Argument)` and
        // `List(Singleton)` through distinct aliases that denote one type.
        .name = "issue 11384: Json.to_str through two same-shaped record aliases in nested lists",
        .source_kind = .module,
        .source =
        \\ExtensionApi : {
        \\    utility_functions : List(UtilityFunction),
        \\    singletons : List(Singleton),
        \\}
        \\
        \\UtilityFunction : {
        \\    arguments : List(Argument),
        \\}
        \\
        \\Argument : {
        \\    name : Str,
        \\    type : Str,
        \\}
        \\
        \\Singleton : {
        \\    name : Str,
        \\    type : Str,
        \\}
        \\
        \\main : Str
        \\main = {
        \\    api : ExtensionApi
        \\    api = {
        \\        utility_functions: [{ arguments: [{ name: "angle_rad", type: "float" }] }],
        \\        singletons: [{ name: "Engine", type: "EngineType" }],
        \\    }
        \\    Json.to_str(api)
        \\}
        ,
        .expected = .{ .inspect_str = "\"{\\\"singletons\\\":[{\\\"name\\\":\\\"Engine\\\",\\\"type\\\":\\\"EngineType\\\"}],\\\"utility_functions\\\":[{\\\"arguments\\\":[{\\\"name\\\":\\\"angle_rad\\\",\\\"type\\\":\\\"float\\\"}]}]}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11384
        // Same-shaped nominal types stay distinct codec subjects: each list
        // decodes through its own nominal's derived parser.
        .name = "issue 11384: Json.parse through two same-shaped nominal records in nested lists",
        .source_kind = .module,
        .source =
        \\ExtensionApi : {
        \\    utility_functions : List(UtilityFunction),
        \\    singletons : List(Singleton),
        \\}
        \\
        \\UtilityFunction : {
        \\    arguments : List(Argument),
        \\}
        \\
        \\Argument := { name : Str, type : Str }.{ parser_for : _ }
        \\
        \\Singleton := { name : Str, type : Str }.{ parser_for : _ }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try(ExtensionApi, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"utility_functions\":[{\"arguments\":[{\"name\":\"angle_rad\",\"type\":\"float\"}]}],\"singletons\":[{\"name\":\"Engine\",\"type\":\"EngineType\"}]}")
        \\    match decoded {
        \\        Ok(api) => {
        \\            args = List.join_map(api.utility_functions, |f| List.map(f.arguments, |Argument.({ name, type })| "${name}:${type}"))
        \\            singles = List.map(api.singletons, |Singleton.({ name, type })| "${name}:${type}")
        \\            Str.join_with(List.concat(args, singles), ",")
        \\        }
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"angle_rad:float,Engine:EngineType\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // A record field whose type is a record-backed nominal with a derived
        // parser parses through the nominal's own derivation, inlined into the
        // outer record's parser.
        .name = "issue 11563: Json.parse record field holding a derived nominal record",
        .source_kind = .module,
        .source =
        \\Plain := { name : Str }.{ parser_for : _ }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try({ c : Plain }, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"c\":{\"name\":\"n\"}}")
        \\    match decoded {
        \\        Ok({ c: Plain.({ name }) }) => name
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"n\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // The nested nominal has a defaulted field and sits beside a plain field.
        .name = "issue 11563: Json.parse derived nominal with a defaulted field beside a plain field",
        .source_kind = .module,
        .source =
        \\Counted := { name : Str, count : U8 ?? 10 }.{ parser_for : _ }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try({ c : Counted, k : Str }, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"c\":{\"name\":\"n\"},\"k\":\"v\"}")
        \\    match decoded {
        \\        Ok({ c: Counted.({ name, count }), k }) => "${name} ${count.to_str()} ${k}"
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"n 10 v\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // The derived nominal is nested in a record inside a list.
        .name = "issue 11563: Json.parse derived nominal inside a record inside a list",
        .source_kind = .module,
        .source =
        \\Plain := { name : Str }.{ parser_for : _ }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try({ items : List({ b : Plain }) }, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"items\":[{\"b\":{\"name\":\"x\"}},{\"b\":{\"name\":\"y\"}}]}")
        \\    match decoded {
        \\        Ok({ items }) => Str.join_with(List.map(items, |{ b: Plain.({ name }) }| name), ",")
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"x,y\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // The outer record and the nested nominal both parse the same tag union.
        .name = "issue 11563: Json.parse tag union shared by a record and its nested derived nominal",
        .source_kind = .module,
        .source =
        \\Choice : [A, B(Str)]
        \\
        \\Inner := { t : Choice }.{ parser_for : _ }
        \\
        \\describe : Choice -> Str
        \\describe = |choice|
        \\    match choice {
        \\        A => "A"
        \\        B(s) => "B ${s}"
        \\    }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try({ t : Choice, inner : Inner }, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"t\":\"A\",\"inner\":{\"t\":{\"B\":\"x\"}}}")
        \\    match decoded {
        \\        Ok({ t, inner: Inner.({ t: inner_t }) }) => "${describe(t)}/${describe(inner_t)}"
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"A/B x\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // The outer record and the nested nominal both encode a string and a list
        // of strings.
        .name = "issue 11563: Json.to_str scalar and list shared by a record and its nested derived nominal",
        .source_kind = .module,
        .source =
        \\Inner := { name : Str, ys : List(Str) }.{ encoder_for : _ }
        \\
        \\main : Str
        \\main = {
        \\    value : { s : Str, xs : List(Str), inner : Inner }
        \\    value = { s: "p", xs: ["q"], inner: Inner.({ name: "x", ys: ["y"] }) }
        \\    Json.to_str(value)
        \\}
        ,
        .expected = .{ .inspect_str = "\"{\\\"inner\\\":{\\\"name\\\":\\\"x\\\",\\\"ys\\\":[\\\"y\\\"]},\\\"s\\\":\\\"p\\\",\\\"xs\\\":[\\\"q\\\"]}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // The outer record and the nested nominal both encode the same tag union.
        .name = "issue 11563: Json.to_str tag union shared by a record and its nested derived nominal",
        .source_kind = .module,
        .source =
        \\Choice : [A, B(Str)]
        \\
        \\Inner := { t : Choice }.{ encoder_for : _ }
        \\
        \\main : Str
        \\main = {
        \\    value : { t : Choice, inner : Inner }
        \\    value = { t: A, inner: Inner.({ t: B("x") }) }
        \\    Json.to_str(value)
        \\}
        ,
        .expected = .{ .inspect_str = "\"{\\\"inner\\\":{\\\"t\\\":{\\\"B\\\":\\\"x\\\"}},\\\"t\\\":\\\"A\\\"}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // The outer record and the nested nominal both encode a null.
        .name = "issue 11563: Json.to_str null shared by a record and its nested derived nominal",
        .source_kind = .module,
        .source =
        \\Inner := { n : Try(Str, [Null]) }.{ encoder_for : _ }
        \\
        \\main : Str
        \\main = {
        \\    value : { m : Try(Str, [Null]), inner : Inner }
        \\    value = { m: Err(Null), inner: Inner.({ n: Ok("x") }) }
        \\    Json.to_str(value)
        \\}
        ,
        .expected = .{ .inspect_str = "\"{\\\"inner\\\":{\\\"n\\\":\\\"x\\\"},\\\"m\\\":null}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // A record with two fields of one record-backed derived nominal: the
        // generated codec calls for both fields must compile and parse, with
        // each field resolved through the nominal's own derivation.
        .name = "issue 11563: Json.parse one derived nominal record in two fields of a record",
        .source_kind = .module,
        .source =
        \\Plain := { name : Str }.{ parser_for : _ }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try({ c : Plain, d : Plain }, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"c\":{\"name\":\"a\"},\"d\":{\"name\":\"b\"}}")
        \\    match decoded {
        \\        Ok({ c: Plain.({ name: n1 }), d: Plain.({ name: n2 }) }) => "${n1}${n2}"
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"ab\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // Both fields of one derived nominal encode through the one derivation
        // that covers the nominal.
        .name = "issue 11563: Json.to_str one derived nominal record in two fields of a record",
        .source_kind = .module,
        .source =
        \\Plain := { name : Str }.{ encoder_for : _ }
        \\
        \\main : Str
        \\main = Json.to_str({ c: Plain.({ name: "a" }), d: Plain.({ name: "b" }) })
        ,
        .expected = .{ .inspect_str = "\"{\\\"c\\\":{\\\"name\\\":\\\"a\\\"},\\\"d\\\":{\\\"name\\\":\\\"b\\\"}}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        .name = "issue 11563: Json.parse one derived tag-union nominal in two fields of a record",
        .source_kind = .module,
        .source =
        \\P := [A, B(Str)].{ parser_for : _ }
        \\
        \\describe : P -> Str
        \\describe = |p|
        \\    match p {
        \\        A => "A"
        \\        B(s) => s
        \\    }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try({ c : P, d : P }, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"c\":\"A\",\"d\":{\"B\":\"x\"}}")
        \\    match decoded {
        \\        Ok({ c, d }) => "${describe(c)}${describe(d)}"
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"Ax\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // The nominal is reached first as a list element and then as a field.
        .name = "issue 11563: Json.parse one derived nominal as a list element and as a field",
        .source_kind = .module,
        .source =
        \\Plain := { name : Str }.{ parser_for : _ }
        \\
        \\name_of : Plain -> Str
        \\name_of = |Plain.({ name })| name
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try({ c : List(Plain), d : Plain }, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"c\":[{\"name\":\"a\"},{\"name\":\"b\"}],\"d\":{\"name\":\"c\"}}")
        \\    match decoded {
        \\        Ok({ c, d }) => Str.concat(Str.join_with(List.map(c, name_of), ""), name_of(d))
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"abc\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // A recursive derived nominal reaches its own application inside its
        // backing; that occurrence resolves to the nominal's own derivation.
        .name = "issue 11563: Json.parse recursive derived nominal record",
        .source_kind = .module,
        .source =
        \\Node := { name : Str, kids : List(Node) }.{ parser_for : _ }
        \\
        \\names : Node -> Str
        \\names = |Node.({ name, kids })|
        \\    List.fold(kids, name, |acc, kid| Str.concat(acc, names(kid)))
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try(Node, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"name\":\"a\",\"kids\":[{\"name\":\"b\",\"kids\":[{\"name\":\"c\",\"kids\":[]}]},{\"name\":\"d\",\"kids\":[]}]}")
        \\    match decoded {
        \\        Ok(node) => names(node)
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"abcd\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // The outer union's payloads hold no records, so its spec precomputes
        // nothing; the nested union still builds its own spec.
        .name = "issue 11563: Json.parse derived tag union in a list payload of a derived tag union",
        .source_kind = .module,
        .source =
        \\Inner := [Leaf(Str), Stop].{ parser_for : _ }
        \\Outer := [Wrap(List(Inner))].{ parser_for : _ }
        \\
        \\describe : Inner -> Str
        \\describe = |inner|
        \\    match inner {
        \\        Leaf(s) => s
        \\        Stop => "."
        \\    }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try(Outer, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"Wrap\":[{\"Leaf\":\"a\"},\"Stop\",{\"Leaf\":\"b\"}]}")
        \\    match decoded {
        \\        Ok(Wrap(items)) => Str.join_with(List.map(items, describe), "")
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"a.b\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        .name = "issue 11563: Json.parse derived tag union with a record payload in a list payload of a derived tag union",
        .source_kind = .module,
        .source =
        \\Inner := [Leaf({ x : Str }), Stop].{ parser_for : _ }
        \\Outer := [Wrap(List(Inner))].{ parser_for : _ }
        \\
        \\describe : Inner -> Str
        \\describe = |inner|
        \\    match inner {
        \\        Leaf({ x }) => x
        \\        Stop => "."
        \\    }
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try(Outer, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"Wrap\":[{\"Leaf\":{\"x\":\"a\"}},\"Stop\"]}")
        \\    match decoded {
        \\        Ok(Wrap(items)) => Str.join_with(List.map(items, describe), "")
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"a.\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        .name = "issue 11563: Json round trip of recursive derived tag-union nominal",
        .source_kind = .module,
        .source =
        \\Tree := [Leaf(Str), Node(List(Tree))].{
        \\    encoder_for : _
        \\    parser_for : _
        \\}
        \\
        \\main : Str
        \\main = {
        \\    encoded = Json.to_str(Tree.Node([Tree.Leaf("a"), Tree.Node([Tree.Leaf("b")]), Tree.Node([])]))
        \\    decoded : Try(Tree, [InvalidJson(Str)])
        \\    decoded = Json.parse(encoded)
        \\    match decoded {
        \\        Ok(tree) => Str.concat(encoded, if Json.to_str(tree) == encoded "=" else "!=")
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"{\\\"Node\\\":[{\\\"Leaf\\\":\\\"a\\\"},{\\\"Node\\\":[{\\\"Leaf\\\":\\\"b\\\"}]},{\\\"Node\\\":[]}]}=\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        .name = "issue 11563: Json.to_str mutually recursive derived nominals",
        .source_kind = .module,
        .source =
        \\A := { b : List(B) }.{ encoder_for : _ }
        \\B := { a : List(A), name : Str }.{ encoder_for : _ }
        \\
        \\main : Str
        \\main = Json.to_str(A.({ b: [B.({ a: [A.({ b: [] })], name: "x" })] }))
        ,
        .expected = .{ .inspect_str = "\"{\\\"b\\\":[{\\\"a\\\":[{\\\"b\\\":[]}],\\\"name\\\":\\\"x\\\"}]}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11563
        // Two fields of one nominal with a hand-written parser each record
        // their own checked edge in one method role; the edges' evidence
        // nodes are distinct allocations with equal content.
        .name = "issue 11563: Json.parse one custom-codec nominal in two fields of a record",
        .source_kind = .module,
        .source =
        \\Opt(a) := [
        \\    None,
        \\    Has(a),
        \\].{
        \\    map : Opt(a), (a -> b) -> Opt(b)
        \\    map = |o, f|
        \\        match o {
        \\            Has(a) => Has(f(a))
        \\            None => None
        \\        }
        \\
        \\    with_default : Opt(a), a -> a
        \\    with_default = |o, default|
        \\        match o {
        \\            Has(a) => a
        \\            None => default
        \\        }
        \\
        \\    parser_for : encoding -> (state -> Try({ value : Opt(a), rest : state }, [InvalidJson(Str)]))
        \\        where [
        \\            a.parser_for : encoding -> (state -> Try({ value : a, rest : state }, [InvalidJson(Str)])),
        \\            encoding.parse_null : encoding, state -> Try(state, [InvalidJson(Str)]),
        \\        ]
        \\    parser_for = |encoding| {
        \\        Elem : a
        \\        parse_elem = Elem.parser_for(encoding)
        \\
        \\        |state|
        \\            match encoding.parse_null(state) {
        \\                Ok(rest) => Ok({ value: None, rest })
        \\                Err(InvalidJson(_)) =>
        \\                    match parse_elem(state) {
        \\                        Ok(parsed) => Ok({ value: Has(parsed.value), rest: parsed.rest })
        \\                        Err(InvalidJson(e)) => Err(InvalidJson(e))
        \\                    }
        \\            }
        \\    }
        \\}
        \\
        \\show : Opt(Str) -> Str
        \\show = |o| Opt.with_default(o, "none")
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try({ a : Opt(Str), b : Opt(Str) }, [InvalidJson(Str)])
        \\    decoded = Json.parse("{\"a\":\"x\",\"b\":null}")
        \\    match decoded {
        \\        Ok({ a, b }) => "${show(a)}/${show(b)}"
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"x/none\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11549
        // A self-recursive function whose argument type nests `Try` inside `Try`
        // must specialize under the default strategy: the `Err(NoMatch)` branch
        // recurses with `Ok(Err(Unset))`, which the `Ok(_)` branch returns.
        .name = "issue 11549: self-recursive call with nested Try argument",
        .source_kind = .module,
        .source =
        \\f : Try(Try(U64, [Unset]), [NoMatch]) -> Try(Try(U64, [Unset]), [NoMatch])
        \\f = |val| match val {
        \\    Err(NoMatch) => f(Ok(Err(Unset)))
        \\    Ok(_) => val
        \\}
        \\
        \\main = f(Err(NoMatch))
        ,
        .expected = .{ .inspect_str = "Ok(Err(Unset))" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11549
        // The annotation's output error row is implicitly open, but the body
        // returns its closed argument, so `f`'s checked type has no open rows.
        // The self-call must be recorded against that checked type.
        .name = "issue 11549: self-recursive call with single Try argument",
        .source_kind = .module,
        .source =
        \\f : Try(U64, [NoMatch]) -> Try(U64, [NoMatch])
        \\f = |val| match val {
        \\    Err(NoMatch) => f(Ok(1))
        \\    Ok(_) => val
        \\}
        \\
        \\main = f(Err(NoMatch))
        ,
        .expected = .{ .inspect_str = "Ok(1)" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11549
        // `g` calls `h` before `h` is checked, and `h` calls `g` back. Both
        // calls must be recorded against the callee's checked type, which has
        // no open rows, not against its annotation's implicitly open rows.
        .name = "issue 11549: mutually recursive annotated calls with Try argument",
        .source_kind = .module,
        .source =
        \\g : Try(U64, [NoMatch]) -> Try(U64, [NoMatch])
        \\g = |val| h(val)
        \\
        \\h : Try(U64, [NoMatch]) -> Try(U64, [NoMatch])
        \\h = |val| match val {
        \\    Err(NoMatch) => g(Ok(1))
        \\    Ok(_) => val
        \\}
        \\
        \\main = g(Err(NoMatch))
        ,
        .expected = .{ .inspect_str = "Ok(1)" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11549
        // A method that calls itself through method syntax must record that
        // call against its checked type, which has no open rows, not against
        // its annotation's implicitly open output row.
        .name = "issue 11549: self-recursive method call with Try argument",
        .source_kind = .module,
        .source =
        \\Counter := [Start].{
        \\    step : Counter, Try(U64, [NoMatch]) -> Try(U64, [NoMatch])
        \\    step = |counter, val| match val {
        \\        Err(NoMatch) => counter.step(Ok(1))
        \\        Ok(_) => val
        \\    }
        \\}
        \\
        \\main = {
        \\    counter : Counter
        \\    counter = Start
        \\    counter.step(Err(NoMatch))
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(1)" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11549
        // An annotated recursive function defined inside a block must record
        // its self-call against its checked type, which has no open rows.
        .name = "issue 11549: local self-recursive call with Try argument",
        .source_kind = .module,
        .source =
        \\main = {
        \\    f : Try(U64, [NoMatch]) -> Try(U64, [NoMatch])
        \\    f = |val| match val {
        \\        Err(NoMatch) => f(Ok(1))
        \\        Ok(_) => val
        \\    }
        \\    f(Err(NoMatch))
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(1)" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11549
        // `main` is checked before `step`'s body, so its method call uses
        // `step`'s annotation, whose output error row is implicitly open. The
        // body returns its closed argument, so `step`'s checked type has no
        // open rows, and the call must be recorded against that checked type.
        .name = "issue 11549: method call checked before the annotated method's body",
        .source_kind = .module,
        .source =
        \\main = {
        \\    counter : Counter
        \\    counter = Start
        \\    counter.step(Err(NoMatch))
        \\}
        \\
        \\Counter := [Start].{
        \\    step : Counter, Try(U64, [NoMatch]) -> Try(U64, [NoMatch])
        \\    step = |_, val| val
        \\}
        ,
        .expected = .{ .inspect_str = "Err(NoMatch)" },
    },
    .{
        // A function whose result is an alias of `Try` has an implicitly open
        // error row inside the alias. Each call must get its own copy of that
        // row, so one caller can use the result as `[Oops, A]` and another as
        // `[Oops, B]`.
        .name = "aliased result with an implicitly open row is instantiated per call",
        .source_kind = .module,
        .source =
        \\Res : Try(U64, [Oops])
        \\
        \\f : U64 -> Res
        \\f = |_| Err(Oops)
        \\
        \\take_a : Try(U64, [Oops, A]) -> Str
        \\take_a = |res| match res {
        \\    Ok(_) => "ok"
        \\    Err(Oops) => "oops a"
        \\    Err(A) => "a"
        \\}
        \\
        \\take_b : Try(U64, [Oops, B]) -> Str
        \\take_b = |res| match res {
        \\    Ok(_) => "ok"
        \\    Err(Oops) => "oops b"
        \\    Err(B) => "b"
        \\}
        \\
        \\main = (take_a(f(1)), take_b(f(2)))
        ,
        .expected = .{ .inspect_str = "(\"oops a\", \"oops b\")" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11312
        // A non-Str crash message is a type mismatch. Compile-time
        // finalization and lowering must not see the message's erroneous
        // type; the program reports the mismatch and crashes when run.
        .name = "issue 11312: non-Str crash message reports a problem and crashes at runtime instead of panicking",
        .source_kind = .module,
        .source =
        \\poly = || {
        \\    crash YYYYY
        \\    "x"
        \\}
        \\
        \\rDsult = poly() == poly()
        \\
        \\main = rDsult
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11312: callable constant built from a call into a checked error crashes at runtime",
        .source_kind = .module,
        .source =
        \\poly = || {
        \\    crash YYYYY
        \\    "x"
        \\}
        \\
        \\make = |s| |_| s
        \\
        \\g = make(poly())
        \\
        \\main = g(1)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11312: literal conversion whose method reaches a checked error crashes at runtime",
        .source_kind = .module,
        .source =
        \\Tag := [Tag(Str)].{
        \\    from_quote : Str -> Try(Tag, [BadQuotedBytes(Str)])
        \\    from_quote = |str| {
        \\        crash YYYYY
        \\        Ok(Tag(str))
        \\    }
        \\}
        \\
        \\value = "one".Tag
        \\
        \\main = match value {
        \\    Tag(s) => s
        \\}
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11312: constant calling into a checked error crashes when read at runtime",
        .source_kind = .module,
        .source =
        \\poly = || {
        \\    crash YYYYY
        \\    "x"
        \\}
        \\
        \\first = poly()
        \\
        \\main = first
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11502
        // A rejected relation poisons only the use it rejected. Lowering
        // `check` instantiates every parameter's type, so the parameter read
        // by the rejected use must keep its declared type; the use itself
        // becomes the runtime error.
        .name = "issue 11502: rejected equality leaves its operand parameter's type intact",
        .source_kind = .module,
        .source =
        \\M :: [].{
        \\    Ref :: { value : Str }.{
        \\        is_eq : Ref, Ref -> Bool
        \\        is_eq = |left, right| left.value == right.value
        \\    }
        \\
        \\    check : Ref, Str -> Bool
        \\    check = |a, b| a == b
        \\}
        \\
        \\main = M.check({ value: "x" }, "x")
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: rejected method call argument leaves its parameter's type intact",
        .source_kind = .module,
        .source =
        \\M :: [].{
        \\    Ref :: { value : Str }.{
        \\        same : Ref, Ref -> Bool
        \\        same = |left, right| left.value == right.value
        \\    }
        \\
        \\    check : Ref, Str -> Bool
        \\    check = |a, b| a.same(b)
        \\}
        \\
        \\main = M.check({ value: "x" }, "x")
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: rejected arithmetic operand leaves its parameter's type intact",
        .source_kind = .module,
        .source =
        \\M :: [].{
        \\    check : I64, Str -> I64
        \\    check = |n, s| n + s
        \\}
        \\
        \\main = M.check(1, "x")
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: rejected if condition leaves its parameter's type intact",
        .source_kind = .module,
        .source =
        \\M :: [].{
        \\    check : Str, I64 -> I64
        \\    check = |s, n| if s n else 2
        \\}
        \\
        \\main = M.check("x", 1)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: rejected match guard leaves its parameter's type intact",
        .source_kind = .module,
        .source =
        \\M :: [].{
        \\    check : Str, I64 -> I64
        \\    check = |s, n| match n {
        \\        _ if s => 1
        \\        _ => 2
        \\    }
        \\}
        \\
        \\main = M.check("x", 1)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: rejected list element leaves its parameter's type intact",
        .source_kind = .module,
        .source =
        \\M :: [].{
        \\    check : Str -> List(Bool)
        \\    check = |s| [Bool.True, s]
        \\}
        \\
        \\main = M.check("x").len()
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: body rejected by its annotation leaves the returned parameter's type intact",
        .source_kind = .module,
        .source =
        \\M :: [].{
        \\    check : Str -> Bool
        \\    check = |s| s
        \\}
        \\
        \\main = M.check("x")
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: rejected derived equality argument leaves the captured parameter's type intact",
        .source_kind = .module,
        .source =
        \\M :: [].{
        \\    check : Str -> Bool
        \\    check = |b| {
        \\        f = |a| a.is_eq(b)
        \\        f({ v: "x" })
        \\    }
        \\}
        \\
        \\main = M.check("x")
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: rejected use of a top-level value leaves the value's type intact",
        .source_kind = .module,
        .source =
        \\flag : Str
        \\flag = "x"
        \\
        \\check : I64 -> I64
        \\check = |n| if flag n else 2
        \\
        \\main = check(1)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11502: rejected use of an imported value becomes a runtime error",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Flag",
            .source =
            \\Flag := [].{
            \\    flag : Str
            \\    flag = "x"
            \\}
            ,
        }},
        .source =
        \\import Flag
        \\
        \\check : I64 -> I64
        \\check = |n| if Flag.flag n else 2
        \\
        \\main = check(1)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11489
        // An unannotated function whose local recursive helper appends a
        // freshly appended inner list to an outer accumulator in two match
        // branches. Specializing it at `List(Str)` must group the items and
        // produce `[["a"], ["b"]]` rather than failing to lower the nested
        // `append` dispatch.
        .name = "issue 11489: nested append in local recursive helper of generalized function",
        .source_kind = .module,
        .source =
        \\split = |items| {
        \\    aux = |rest, inner_acc, acc| match rest {
        \\        [] => acc
        \\        [h] => acc.append(inner_acc.append(h))
        \\        [f, .. as t] => aux(t, [], acc.append(inner_acc.append(f)))
        \\    }
        \\    aux(items, [], [])
        \\}
        \\
        \\main = split(["a", "b"])
        ,
        .expected = .{ .inspect_str = "[[\"a\"], [\"b\"]]" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11489
        // The grouped result's element type is known only through the local
        // helper's recursive call, so dispatching on each group after `map`
        // must resolve to `List.len` and produce `[1, 1]`.
        .name = "issue 11489: method dispatch on groups built by local recursive helper",
        .source_kind = .module,
        .source =
        \\split = |items| {
        \\    aux = |rest, inner_acc, acc| match rest {
        \\        [] => acc
        \\        [h, .. as t] => aux(t, [], acc.append(inner_acc.append(h)))
        \\    }
        \\    aux(items, [], [])
        \\}
        \\
        \\main = split(["a", "b"]).map(|group| group.len())
        ,
        .expected = .{ .inspect_str = "[1, 1]" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11622
        // `run` is unannotated, so its body reads `stmt.host` on an open
        // record parameter. The call from `query` lifts the opaque `Stmt` into
        // that record inside `Stmt`'s own module, which the checker permits,
        // so the specialization at `Stmt` must read the field through the
        // opaque backing. `prepare` and `step` share the `DbErr` tag, so the
        // two `?` error rows must merge into one union.
        .name = "issue 11622: unannotated opaque method reading its backing field, dispatched after ?",
        .source_kind = .module,
        .source =
        \\Stmt :: { host : U64 }.{
        \\    run = |stmt|
        \\        match step(stmt.host)? {
        \\            Done => Ok(stmt.host)
        \\            Row => Err(TooManyRows)
        \\        }
        \\}
        \\
        \\prepare : Str -> Try(Stmt, [DbErr(Str)])
        \\prepare = |_sql| Ok(Stmt.{ host: 0 })
        \\
        \\query = |sql| {
        \\    stmt = prepare(sql)?
        \\    stmt.run()
        \\}
        \\
        \\step : U64 -> Try([Row, Done], [DbErr(Str)])
        \\step = |_host| Ok(Done)
        \\
        \\main = query("select 1")
        ,
        .expected = .{ .inspect_str = "Ok(0)" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11622
        // `inner_host` is an unannotated record-polymorphic helper. Both opaque
        // types are lifted into its record parameter inside their own module,
        // so each segment of `r.inner.host` must read through an opaque
        // backing in the specialization at `Outer`.
        .name = "issue 11622: record-polymorphic helper reads a field chain through nested opaque types",
        .source_kind = .module,
        .source =
        \\Inner :: { host : U64 }
        \\
        \\Outer :: { inner : Inner, port : U64 }
        \\
        \\inner_host = |r| r.inner.host + r.port
        \\
        \\main = inner_host(Outer.{ inner: Inner.{ host: 40 }, port: 2 })
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11668
        // The literal's target `Sql(a)` gets `a` from the record argument, whose
        // field kind no use pins. `run`'s scheme does not quantify that kind, so
        // it is decided as required and the conversion is fixed in `run`.
        .name = "issue 11668: from_quote literal argument whose type parameter comes from a record argument",
        .source_kind = .module,
        .source =
        \\Sql(a) := { text : Str }.{
        \\    from_quote : Str -> Try(Sql(a), [BadQuotedBytes(Str)])
        \\    from_quote = |raw| Ok(Sql.{ text: raw })
        \\}
        \\
        \\query : Sql(a), a -> Str
        \\query = |sql, _| sql.text
        \\
        \\run : {} -> Str
        \\run = |_| query("select 1", { id: 1.I32 })
        \\
        \\main = run({})
        ,
        .expected = .{ .inspect_str = "\"select 1\"" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11668
        // The numeral flavor of the same open-target literal conversion.
        .name = "issue 11668: from_numeral literal argument whose type parameter comes from a record argument",
        .source_kind = .module,
        .source =
        \\Tally(a) := { count : I64 }.{
        \\    from_numeral : Numeral -> Try(Tally(a), [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(Tally.{ count: 7 })
        \\}
        \\
        \\total : Tally(a), a -> I64
        \\total = |tally, _| tally.count
        \\
        \\run : {} -> I64
        \\run = |_| total(3, { id: 1.I32 })
        \\
        \\main = run({})
        ,
        .expected = .{ .inspect_str = "7" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/11668
        // `wrap` returns the record, so its scheme quantifies the field's kind
        // and the literal's conversion depends on `wrap`'s instance: it is
        // fixed at the call, which leaves the kind unpinned.
        .name = "issue 11668: from_numeral literal argument whose record's field kind the enclosing scheme quantifies",
        .source_kind = .module,
        .source =
        \\Tally(a) := { count : I64 }.{
        \\    from_numeral : Numeral -> Try(Tally(a), [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(Tally.{ count: 7 })
        \\}
        \\
        \\total : Tally(a), a -> I64
        \\total = |tally, _| tally.count
        \\
        \\wrap = |v| {
        \\    r = { id: v }
        \\    (r, total(3, r))
        \\}
        \\
        \\main = wrap(1.I32).1
        ,
        .expected = .{ .inspect_str = "7" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11668
        // The literal's target `Sql({ n : Str })` is fixed by a later field
        // access in the same monomorphic body.
        .name = "issue 11668: from_quote literal whose target record is fixed by a later use",
        .source_kind = .module,
        .source =
        \\Sql(a) := { text : Str }.{
        \\    from_quote : Str -> Try(Sql(a), [BadQuotedBytes(Str)])
        \\    from_quote = |raw| Ok(Sql.{ text: raw })
        \\}
        \\
        \\query : Sql(a) -> Try(a, [X])
        \\query = |_| Err(X)
        \\
        \\run : {} -> Try(Str, [X])
        \\run = |_| {
        \\    row = query("select 1")?
        \\    Ok(row.n)
        \\}
        \\
        \\main = run({})
        ,
        .expected = .{ .inspect_str = "Err(X)" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11674
        // `from_quote`'s `where` clause asks for a derived `I32.parser_for`;
        // the literal inside `run` converts at `Sql(I32)`.
        .name = "issue 11674: from_quote literal whose where clause needs a derived parser_for",
        .source_kind = .module,
        .source =
        \\Sql(a) := { text : Str }.{
        \\    from_quote : Str -> Try(Sql(a), [BadQuotedBytes(Str)])
        \\        where [a.parser_for : Fmt -> (U8 -> Try({ value : a, rest : U8 }, [Bad]))]
        \\    from_quote = |raw| Ok(Sql.{ text: raw })
        \\}
        \\
        \\Fmt := [Default].{
        \\    parse_i32 : Fmt, U8 -> Try({ value : I32, rest : U8 }, [Bad])
        \\    parse_i32 = |_, state| Ok({ value: 0, rest: state })
        \\}
        \\
        \\query : Sql(a) -> Try(List(a), [X])
        \\query = |_| Ok([])
        \\
        \\run : {} -> Try(List(I32), [X])
        \\run = |_| query("select 1")
        \\
        \\main = run({})
        ,
        .expected = .{ .inspect_str = "Ok([])" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11669
        // `from_quote` calls a derived `I32.parser_for` whose error row is the
        // `where` clause's open `err`, which includes the parser's `Bad`.
        .name = "issue 11669: from_quote calling a derived parser_for with an open error row",
        .source_kind = .module,
        .source =
        \\Sql(a) := { text : Str }.{
        \\    from_quote : Str -> Try(Sql(a), [BadQuotedBytes(Str)])
        \\        where [a.parser_for : Fmt -> (U8 -> Try({ value : a, rest : U8 }, err))]
        \\    from_quote = |raw| {
        \\        A : a
        \\        _ = A.parser_for(Fmt.Default)
        \\        Ok(Sql.{ text: raw })
        \\    }
        \\}
        \\
        \\Fmt := [Default].{
        \\    parse_i32 : Fmt, U8 -> Try({ value : I32, rest : U8 }, [Bad])
        \\    parse_i32 = |_, state| Ok({ value: 0, rest: state })
        \\}
        \\
        \\sql : Sql(I32)
        \\sql = "select 1"
        \\
        \\main = sql.text
        ,
        .expected = .{ .inspect_str = "\"select 1\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11725
        // `from_quote`'s `where` clause asks for a derived `parser_for` of a
        // record row that the caller returns inside a tag union
        // (`[Nope, Yes(row)]`); `run` converts a `from_quote` literal there.
        // Expected: the program checks cleanly and `main` evaluates to `Nope`.
        .name = "issue 11725: from_quote where clause derived parser_for of record row returned in tag union",
        .source_kind = .module,
        .source =
        \\Fmt := {}.{
        \\    parse_record_start = |_, s| Ok(Uncounted(s))
        \\    parse_record_field = |_, _, s| Ok(Done(s))
        \\    parse_record_after_field = |_, s| Ok(Continue(s))
        \\    skip_record_field = |_, s| Ok(s)
        \\}
        \\
        \\Sql(row) := {}.{
        \\    from_quote : Str -> Try(Sql(row), [BadQuotedBytes(Str)])
        \\        where [row.parser_for : Fmt -> ({} -> Try({ value : row, rest : {} }, _))]
        \\    from_quote = |_| Ok(Sql.({}))
        \\}
        \\
        \\query : Sql(row) -> [Nope, Yes(row)]
        \\query = |_| Nope
        \\
        \\run : {} -> [Nope, Yes({})]
        \\run = |_| query("")
        \\
        \\main = run({})
        ,
        .expected = .{ .inspect_str = "Nope" },
    },
    .{
        .name = "issue 11725: from_numeral retains nested parser_for evidence",
        .source_kind = .module,
        .source =
        \\Fmt := {}.{
        \\    parse_record_start = |_, s| Ok(Uncounted(s))
        \\    parse_record_field = |_, _, s| Ok(Done(s))
        \\    parse_record_after_field = |_, s| Ok(Continue(s))
        \\    skip_record_field = |_, s| Ok(s)
        \\}
        \\
        \\Sql(row) := {}.{
        \\    from_numeral : Numeral -> Try(Sql(row), [InvalidNumeral(Str)])
        \\        where [row.parser_for : Fmt -> ({} -> Try({ value : row, rest : {} }, _))]
        \\    from_numeral = |_| Ok(Sql.({}))
        \\}
        \\
        \\query : Sql(row) -> [Nope, Yes(row)]
        \\query = |_| Nope
        \\
        \\run : {} -> [Nope, Yes({})]
        \\run = |_| query(0)
        \\
        \\main = run({})
        ,
        .expected = .{ .inspect_str = "Nope" },
    },
    .{
        .name = "issue 11725: dependent from_quote rejection in an untaken branch is eager",
        .source_kind = .module,
        .source =
        \\Fmt := {}.{
        \\    parse_record_start = |_, s| Ok(Uncounted(s))
        \\    parse_record_field = |_, _, s| Ok(Done(s))
        \\    parse_record_after_field = |_, s| Ok(Continue(s))
        \\    skip_record_field = |_, s| Ok(s)
        \\}
        \\
        \\Sql(row) := {}.{
        \\    from_quote : Str -> Try(Sql(row), [BadQuotedBytes(Str)])
        \\        where [row.parser_for : Fmt -> ({} -> Try({ value : row, rest : {} }, _))]
        \\    from_quote = |_| Err(BadQuotedBytes("rejected"))
        \\}
        \\
        \\query : Sql(row) -> [Nope, Yes(row)]
        \\query = |_| Nope
        \\
        \\run : {} -> [Nope, Yes({})]
        \\run = |_| if False query("") else Nope
        \\
        \\main = run({})
        ,
        .expected = .problem,
    },
    .{
        .name = "issue 11725: uninstantiated from_quote evidence has no conversion root",
        .source_kind = .module,
        .source =
        \\Fmt := {}.{
        \\    parse_record_start = |_, s| Ok(Uncounted(s))
        \\    parse_record_field = |_, _, s| Ok(Done(s))
        \\    parse_record_after_field = |_, s| Ok(Continue(s))
        \\    skip_record_field = |_, s| Ok(s)
        \\}
        \\
        \\Sql(row) := {}.{
        \\    from_quote : Str -> Try(Sql(row), [BadQuotedBytes(Str)])
        \\        where [row.parser_for : Fmt -> ({} -> Try({ value : row, rest : {} }, _))]
        \\    from_quote = |_| Err(BadQuotedBytes("rejected"))
        \\}
        \\
        \\query : Sql(row) -> [Nope, Yes(row)]
        \\query = |_| Nope
        \\
        \\run : {} -> [Nope, Yes({})]
        \\run = |_| query("")
        \\
        \\main = 0.I64
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "issue 11725: from_quote codec evidence follows distinct row specializations",
        .source_kind = .module,
        .source =
        \\Fmt := {}.{
        \\    parse_record_start = |_, s| Ok(Uncounted(s))
        \\    parse_record_field = |_, _, s| Ok(Done(s))
        \\    parse_record_after_field = |_, s| Ok(Continue(s))
        \\    skip_record_field = |_, s| Ok(s)
        \\}
        \\
        \\Sql(row) := {}.{
        \\    from_quote : Str -> Try(Sql(row), [BadQuotedBytes(Str)])
        \\        where [row.parser_for : Fmt -> ({} -> Try({ value : row, rest : {} }, _))]
        \\    from_quote = |_| Ok(Sql.({}))
        \\}
        \\
        \\query : Sql(row) -> [Nope, Yes(row)]
        \\query = |_| Nope
        \\
        \\run : {} -> [Nope, Yes(row)]
        \\    where [row.parser_for : Fmt -> ({} -> Try({ value : row, rest : {} }, _))]
        \\run = |_| query("")
        \\
        \\Row := {}.{
        \\    parser_for : Fmt -> ({} -> Try({ value : Row, rest : {} }, [Bad]))
        \\    parser_for = |_| |s| Ok({ value: Row.({}), rest: s })
        \\}
        \\
        \\as_record : [Nope, Yes({})]
        \\as_record = run({})
        \\as_nominal : [Nope, Yes(Row)]
        \\as_nominal = run({})
        \\main = (as_record, as_nominal)
        ,
        .expected = .{ .inspect_str = "(Nope, Nope)" },
    },
    .{
        // A `?` on a closed error row read out of a nominal payload contributes
        // that row's tags to the annotated result without closing it (design.md
        // "Row Subsumption"), so the result also holds `NotAFunction` and the
        // `?` return's error row joins it (design.md "Row Joins").
        .name = "try suffix on a closed error row from a nominal payload widens into the result",
        .source_kind = .module,
        .source =
        \\Holder := [H({} -> Try(I64, [WrongArity, TypeMismatch]))].{
        \\    run : Holder -> Try(I64, _)
        \\    run = |h|
        \\        match h {
        \\            H(fn) => {
        \\                n = fn({})?
        \\                if n > 0 Ok(n) else Err(NotAFunction)
        \\            }
        \\        }
        \\}
        \\
        \\main = Holder.run(H(|_| Err(WrongArity))) == Err(WrongArity)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // The same `?` on a closed error row read out of a function parameter.
        .name = "try suffix on a closed error row from a function parameter widens into the result",
        .source_kind = .module,
        .source =
        \\run : ({} -> Try(I64, [WrongArity, TypeMismatch])) -> Try(I64, _)
        \\run = |fn| {
        \\    n = fn({})?
        \\    if n > 0 Ok(n) else Err(NotAFunction)
        \\}
        \\
        \\main = run(|_| Err(WrongArity)) == Err(WrongArity)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11769
        // A custom encoder_for calls another type's derived `encoder_for : _`
        // by name, so both values encode through Flag's derived encoder.
        .name = "issue 11769: custom encoder_for calls a derived encoder_for by name",
        .source_kind = .module,
        .source =
        \\Flag := [On, Off].{
        \\    encoder_for : _
        \\}
        \\
        \\Wrap := [W(Flag)].{
        \\    encoder_for = |encoding| {
        \\        encode_flag = Flag.encoder_for(encoding)
        \\        |W(flag), state| encode_flag(flag, state)
        \\    }
        \\}
        \\
        \\main : Str
        \\main = "${Json.to_str(Flag.On)} ${Json.to_str(Wrap.W(Flag.Off))}"
        ,
        .expected = .{ .inspect_str = "\"\\\"On\\\" \\\"Off\\\"\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11769
        // A builtin type's derived encoder_for, called by name.
        .name = "issue 11769: custom encoder_for calls a builtin derived encoder_for by name",
        .source_kind = .module,
        .source =
        \\Wrap := [W(Bool)].{
        \\    encoder_for = |encoding| {
        \\        encode_bool = Bool.encoder_for(encoding)
        \\        |W(b), state| encode_bool(b, state)
        \\    }
        \\}
        \\
        \\main : Str
        \\main = Json.to_str(Wrap.W(Bool.True))
        ,
        .expected = .{ .inspect_str = "\"true\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11769
        // A record-backed derived encoder_for reached through a type alias.
        .name = "issue 11769: derived encoder_for of a record backing called through a type alias",
        .source_kind = .module,
        .source =
        \\Point := { x : I64, y : I64 }.{
        \\    encoder_for : _
        \\}
        \\
        \\P : Point
        \\
        \\Wrap := [W(Point)].{
        \\    encoder_for = |encoding| {
        \\        encode_point = P.encoder_for(encoding)
        \\        |W(point), state| encode_point(point, state)
        \\    }
        \\}
        \\
        \\main : Str
        \\main = Json.to_str(Wrap.W(Point.({ x: 1, y: 2 })))
        ,
        .expected = .{ .inspect_str = "\"{\\\"x\\\":1,\\\"y\\\":2}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11769
        // A parameterized owner's derived encoder_for, called by name.
        .name = "issue 11769: derived encoder_for of a parameterized nominal called by name",
        .source_kind = .module,
        .source =
        \\Pair(a) := [Pair(a, a)].{
        \\    encoder_for : _
        \\}
        \\
        \\Wrap := [W(Pair(Str))].{
        \\    encoder_for = |encoding| {
        \\        encode_pair = Pair.encoder_for(encoding)
        \\        |W(pair), state| encode_pair(pair, state)
        \\    }
        \\}
        \\
        \\main : Str
        \\main = Json.to_str(Wrap.W(Pair.Pair("a", "b")))
        ,
        .expected = .{ .inspect_str = "\"{\\\"Pair\\\":[\\\"a\\\",\\\"b\\\"]}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11769
        // A custom parser_for calls another type's derived parser_for by name.
        .name = "issue 11769: custom parser_for calls a derived parser_for by name",
        .source_kind = .module,
        .source =
        \\Flag := [On, Off].{
        \\    parser_for : _
        \\}
        \\
        \\Wrap := [W(Flag)].{
        \\    parser_for = |format| {
        \\        parse_flag = Flag.parser_for(format)
        \\        |state| {
        \\            parsed = parse_flag(state)?
        \\            Ok({ value: W(parsed.value), rest: parsed.rest })
        \\        }
        \\    }
        \\}
        \\
        \\main : Str
        \\main = {
        \\    decoded : Try(Wrap, [InvalidJson(Str)])
        \\    decoded = Json.parse("\"Off\"")
        \\    match decoded {
        \\        Ok(W(Off)) => "off"
        \\        Ok(W(On)) => "on"
        \\        Err(_) => "failed"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"off\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11769
        // Derived is_eq and to_hash called by name.
        .name = "issue 11769: derived is_eq called by name",
        .source_kind = .module,
        .source =
        \\Flag := [On, Off].{
        \\    is_eq : _
        \\}
        \\
        \\main : Bool
        \\main = Flag.is_eq(Flag.On, Flag.On) and !Flag.is_eq(Flag.On, Flag.Off)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11861
        // A derived encoder_for called with a generic format belongs to the
        // caller's scheme even when a numeric-default drain runs first, so an
        // unused caller that feeds it the wrong value type still checks.
        .name = "issue 11861: unused generic caller of a derived encoder_for with a mismatched value",
        .source_kind = .module,
        .source =
        \\A := { x : U64 }.{
        \\    encoder_for : _
        \\}
        \\
        \\B := [W].{
        \\    encoder_for = |e| {
        \\        i = A.encoder_for(e)
        \\        |W, s| i({ x: 1 }, s)
        \\    }
        \\}
        \\
        \\main : Str
        \\main = "ok"
        ,
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11861
        // The derived encoder_for call relates its signature to the call, so
        // the encoder takes an `A`, and the record literal passed to it is
        // checked against `A` and constructs one.
        .name = "issue 11861: using a generic caller of a derived encoder_for encodes the value it constructs",
        .source_kind = .module,
        .source =
        \\A := { x : U64 }.{
        \\    encoder_for : _
        \\}
        \\
        \\B := [W].{
        \\    encoder_for = |e| {
        \\        i = A.encoder_for(e)
        \\        |W, s| i({ x: 1 }, s)
        \\    }
        \\}
        \\
        \\main : Str
        \\main = Json.to_str(B.W)
        ,
        .expected = .{ .inspect_str = "\"{\\\"x\\\":1}\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/14292
        // The encoder relation waits for the match to close the tag row, and
        // its payload type is each use's to choose, so the definition has no
        // derivation of its own to publish.
        .name = "issue 14292: unannotated function encodes a tag union before matching on it",
        .source_kind = .module,
        .source =
        \\f = |x| {
        \\    json = Json.to_str(x)
        \\    match x {
        \\        None => (json, 0)
        \\        Some(n) => (json, n)
        \\    }
        \\}
        \\
        \\main = f(Some(3.U8))
        ,
        .expected = .{ .inspect_str = "(\"{\\\"Some\\\":3}\", 3)" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/14554
        // The literal takes its default at the function's boundary, while the
        // field beside it is encoded at the type each use supplies.
        .name = "issue 14554: unannotated function encodes a literal beside its parameter at two types",
        .source_kind = .module,
        .source =
        \\log_line = |text| Json.to_str({ level: "info", text })
        \\
        \\main = (log_line("started"), log_line(5.U8))
        ,
        .expected = .{ .inspect_str = "(\"{\\\"level\\\":\\\"info\\\",\\\"text\\\":\\\"started\\\"}\", \"{\\\"level\\\":\\\"info\\\",\\\"text\\\":5}\")" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11770
        // A method annotated `_` whose body is erroneous has no declared
        // callable type, so its declaration is rejected like an unannotated
        // one instead of publishing a lambda whose checked type is not a
        // function.
        .name = "issue 11770: erroneous method annotated with a hole dispatched through a where clause",
        .source_kind = .module,
        .source =
        \\T := [T].{
        \\    show : _
        \\    show = |t| nope(t)
        \\}
        \\
        \\render : a -> Str where [a.show : a -> Str]
        \\render = |value| value.show()
        \\
        \\main = render(T.T)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11770: erroneous method annotated with a hole called on a value",
        .source_kind = .module,
        .source =
        \\T := [T].{
        \\    show : _
        \\    show = |t| nope(t)
        \\}
        \\
        \\show_it = |value| value.show()
        \\
        \\main = show_it(T.T)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11770: erroneous method annotated with a hole called through a type parameter",
        .source_kind = .module,
        .source =
        \\T := [T].{
        \\    show : _
        \\    show = |t| nope(t)
        \\}
        \\
        \\render : a -> Str where [a.show : a -> Str]
        \\render = |value| {
        \\    A : a
        \\    A.show(value)
        \\}
        \\
        \\main = render(T.T)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11770: method annotated with a hole calling a declaration with no value",
        .source_kind = .module,
        .source =
        \\missing : T -> Str
        \\
        \\T := [T].{
        \\    show : _
        \\    show = |t| missing(t)
        \\}
        \\
        \\render : a -> Str where [a.show : a -> Str]
        \\render = |value| value.show()
        \\
        \\main = render(T.T)
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11770: method annotated with a hole and a valid body dispatches through a where clause",
        .source_kind = .module,
        .source =
        \\T := [T].{
        \\    show : _
        \\    show = |_t| "shown"
        \\}
        \\
        \\render : a -> Str where [a.show : a -> Str]
        \\render = |value| value.show()
        \\
        \\main = render(T.T)
        ,
        .expected = .{ .inspect_str = "\"shown\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11846
        .name = "issue 11846: unused local annotated with a recursive alias",
        .source_kind = .module,
        .source =
        \\T : T
        \\
        \\main = {
        \\    x : T
        \\    x = 1
        \\
        \\    {}
        \\}
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11846: unused local annotated with an undeclared type",
        .source_kind = .module,
        .source =
        \\main = {
        \\    x : Nope
        \\    x = 1
        \\
        \\    {}
        \\}
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/11844
        .name = "issue 11844: top-level record destructure missing a field",
        .source_kind = .module,
        .source =
        \\{ host, port } = { host: "localhost" }
        \\
        \\main = host
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11844: top-level record destructure using the missing field",
        .source_kind = .module,
        .source =
        \\{ host, port } = { host: "localhost" }
        \\
        \\main = port
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        .name = "issue 11844: top-level tuple destructure with the wrong arity",
        .source_kind = .module,
        .source =
        \\(a, b) = (1, 2, 3)
        \\
        \\main = a
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        // Concrete dispatch replay: later uses of `big` select each `step`
        // from the first use's settled instance, and publish its `bump`.
        .name = "issue 11801: replayed method chain computes each use's own values",
        .source_kind = .module,
        .source =
        \\Wrap(a) := [W(a)].{
        \\  step : Wrap(a) -> Wrap(a) where [a.bump : a -> a]
        \\  step = |Wrap.W(x)| Wrap.W(x.bump())
        \\}
        \\
        \\Cnt := [Cnt(I64)].{
        \\  bump : Cnt -> Cnt
        \\  bump = |Cnt.Cnt(n)| Cnt.Cnt(n + 1)
        \\  pair_with : Cnt, b -> (Cnt, b)
        \\  pair_with = |c, x| (c, x)
        \\}
        \\
        \\big = |a| a.step().step().step()
        \\
        \\value : Wrap(Cnt) -> I64
        \\value = |Wrap.W(Cnt.Cnt(n))| n
        \\
        \\small : (Cnt, U8)
        \\small = Cnt.Cnt(1.I64).pair_with(200)
        \\
        \\wide : (Cnt, I32)
        \\wide = Cnt.Cnt(2.I64).pair_with(-70000)
        \\
        \\main = (value(big(Wrap.W(Cnt.Cnt(0.I64)))), value(big(Wrap.W(Cnt.Cnt(10.I64)))), value(Wrap.W(Cnt.Cnt(5.I64)).step()), small.1, wide.1)
        ,
        .expected = .{ .inspect_str = "(3, 13, 6, 200, -70000)" },
    },
    .{
        // Whole-use replay: the first use makes `big` replayable, the last
        // `I64` use takes the second one's settled instance, and the `U8` use
        // settles its own.
        .name = "issue 11801: replayed uses compute each use's own values",
        .source_kind = .module,
        .source =
        \\big = |a| a.map(|x| x + 1).map(|x| x * 2)
        \\
        \\main = (big([1.I64, 5]), big([2.I64]), big([3.U8]), big([4.I64]))
        ,
        .expected = .{ .inspect_str = "([4, 12], [6], [8], [10])" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12051
        // `List.get` and `List.set` return `Try`, so this insertion sort has
        // type errors. With `replace` left unannotated, compilation must still
        // report those problems and evaluation must reach the runtime error
        // rather than segfaulting.
        .name = "issue 12051: unannotated replace helper in insertion sort with type errors",
        .source_kind = .module,
        .source =
        \\f : List(U64) -> List(U64)
        \\f = |array| g(array, 1)
        \\
        \\g = |array, i| {
        \\    if i < array.len() {
        \\        x = array.get(i)
        \\        (arr, j) = shift(array, x, i)
        \\        g(replace(arr, j, x), i + 1)
        \\    } else {
        \\        array
        \\    }
        \\}
        \\
        \\shift = |array, x, j| {
        \\    if array.get(j - 1) > x {
        \\        shift(replace(array, j, array.get(j - 1)), x, j - 1)
        \\    } else {
        \\        (array, j)
        \\    }
        \\}
        \\
        \\replace = |array, idx, elem| array.set(idx, elem)
        \\
        \\main = f([2, 1])
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12051
        // The well-typed form of the same insertion sort keeps every helper
        // unannotated, so its recursive calls forward the same dispatch
        // evidence, and must sort correctly.
        .name = "issue 12051: unannotated replace helper in well-typed insertion sort",
        .source_kind = .module,
        .source =
        \\f : List(U64) -> List(U64)
        \\f = |array| g(array, 1)
        \\
        \\g = |array, i| {
        \\    if i < array.len() {
        \\        x = array.get(i) ?? 0
        \\        (arr, j) = shift(array, x, i)
        \\        g(replace(arr, j, x), i + 1)
        \\    } else {
        \\        array
        \\    }
        \\}
        \\
        \\shift = |array, x, j| {
        \\    if j > 0 and (array.get(j - 1) ?? 0) > x {
        \\        shift(replace(array, j, array.get(j - 1) ?? 0), x, j - 1)
        \\    } else {
        \\        (array, j)
        \\    }
        \\}
        \\
        \\replace = |array, idx, elem| array.set(idx, elem) ?? array
        \\
        \\main = f([3, 1, 2])
        ,
        .expected = .{ .inspect_str = "[1, 2, 3]" },
    },
    .{
        .name = "issue 11993: method call on a nominal type declared in a function body",
        .source_kind = .module,
        .source =
        \\run = |_| {
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count
        \\    }
        \\
        \\    counter = Counter.{ count: 0 }
        \\    count = counter.value()
        \\    expect count == 0
        \\    count
        \\}
        \\
        \\main = run({})
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "issue 11993: unannotated method of a function-body nominal type dispatched at a concrete type",
        .source_kind = .module,
        .source =
        \\run = |_| {
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + 1
        \\    }
        \\
        \\    counter = Counter.{ count: 0 }
        \\    counter.value()
        \\}
        \\
        \\main = run({})
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "issue 11993: a method of a function-body nominal type that captures a local is rejected",
        .source_kind = .module,
        .source =
        \\run = |_| {
        \\    offset = 1
        \\    Counter := { count : U64 }.{
        \\        value = |counter| counter.count + offset
        \\    }
        \\
        \\    counter = Counter.{ count: 0 }
        \\    count = counter.value()
        \\    expect count == 1
        \\    count
        \\}
        \\
        \\main = run({})
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12100
        // Two custom `from_numeral` literals at the same nominal type, next to
        // an `==` on that type, each get their own literal conversion and must
        // evaluate the boolean expression.
        .name = "issue 12100: two from_numeral literals beside == on the same nominal type",
        .source_kind = .module,
        .source =
        \\One :: [].{
        \\    Unit :: I64.{
        \\        is_eq : _
        \\
        \\        from_numeral : Numeral -> Try(Unit, [InvalidNumeral(Str)])
        \\        from_numeral = |_| Ok(Unit.(0))
        \\
        \\        is_lt : Unit, Unit -> Bool
        \\        is_lt = |Unit.(a), Unit.(b)| a < b
        \\    }
        \\}
        \\
        \\check : { a : One.Unit, b : One.Unit } -> Bool
        \\check = |{ a, b }| a < 0 or b < 0 or a == b
        \\
        \\main = check({ a: One.Unit.(1), b: One.Unit.(1) })
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12100
        // The two `plus` relations merge into one declarative relation once
        // `==` unifies their receivers; both dispatches must share its checked
        // target instantiation, including the target's scheme variable.
        .name = "issue 12100: two merged method relations whose target has a scheme variable",
        .source_kind = .module,
        .source =
        \\Unit :: I64.{
        \\    is_eq : _
        \\
        \\    plus : Unit, List(x) -> Unit
        \\    plus = |u, _| u
        \\}
        \\
        \\check : { a : Unit, b : Unit } -> Bool
        \\check = |{ a, b }| a.plus([]) == b.plus([]) and a == b
        \\
        \\main = check({ a: Unit.(1), b: Unit.(1) })
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // A generalized function's literal conversion is committed per
        // specialization: each use converts at its own type, and checking
        // instantiates no target for the literal itself.
        .name = "issue 12100: generalized function literal used at a custom numeral type and at Dec",
        .source_kind = .module,
        .source =
        \\Unit :: I64.{
        \\    from_numeral : Numeral -> Try(Unit, [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(Unit.(42))
        \\
        \\    to_i64 : Unit -> I64
        \\    to_i64 = |Unit.(n)| n
        \\}
        \\
        \\t = || 0
        \\
        \\main = {
        \\    u : Unit
        \\    u = t()
        \\    d : Dec
        \\    d = t()
        \\    (u.to_i64(), d)
        \\}
        ,
        .expected = .{ .inspect_str = "(42, 0.0)" },
    },
    .{
        // A literal no use pins converts at its numeric default.
        .name = "issue 12100: unpinned generalized function literal converts at its numeric default",
        .source_kind = .module,
        .source =
        \\t = || 0
        \\
        \\main = t()
        ,
        .expected = .{ .inspect_str = "0.0" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12095
        // `f`'s body returns its closed parameter through a widening copy, so
        // the result row stays open (design.md "Row Subsumption") and its own
        // recursive call may be used at a wider union; the parameter's row
        // joins the result's at the return (design.md "Row Joins").
        .name = "issue 12095: recursive call result used at a wider tag union than the body forwards",
        .source_kind = .module,
        .source =
        \\f : [A, C] -> [A, C]
        \\f = |a| if a == A a else {
        \\    _x = [f(A), B]
        \\    a
        \\}
        \\
        \\main = f(C)
        ,
        .expected = .{ .inspect_str = "C" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12095
        // `f`'s body constructs its results, so the result row stays open and
        // its recursive call may be used at a wider union.
        .name = "issue 12095: recursive call result used at a wider tag union the body leaves open",
        .source_kind = .module,
        .source =
        \\f : U8 -> [A, C]
        \\f = |n| if n == 0 A else {
        \\    xs = [f(n - 1), B]
        \\    match xs {
        \\        [A, ..] => C
        \\        _ => A
        \\    }
        \\}
        \\
        \\main = f(2)
        ,
        .expected = .{ .inspect_str = "A" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12127
        // `go` captures `kinds`, so `contains` at the tag union's structural
        // equality is owned by the `go` specialization that lowers it. The
        // recursive call lowers a second, identical `go` first; the outer
        // `go`'s own `contains` must not reuse the copy owned by the inner
        // one, which is discarded when the two merge.
        .name = "issue 12127: closed direct call does not reuse a caller-owned specialization from another owner",
        .source_kind = .module,
        .source =
        \\count : List(Str) -> U64
        \\count = |argv| {
        \\    kinds = Dict.empty().insert("v", Value).insert("f", Flag)
        \\    go = |args, acc|
        \\        match args {
        \\            [] => acc
        \\            [a, .. as rest] => go(rest, if [Value].contains(kinds.get(a).ok_or(Flag)) acc + 2 else acc + 1)
        \\        }
        \\    go(argv, 0)
        \\}
        \\
        \\main = count(["v", "f", "v"])
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12127
        // `Dict.update` hands the alteration the stored list, which the
        // dictionary's entries still hold. Once the call to the lookup is
        // inlined, the lookup's result is born unique as a whole, but the list
        // inside it is not, so appending to it must copy rather than write in
        // place.
        .name = "issue 12127: appending to a list updated in place inside a dictionary copies the shared list",
        .source_kind = .module,
        .source =
        \\count : List(Str) -> U64
        \\count = |xs|
        \\    xs.fold(Dict.empty(), |d, s| d.update(s, |ov| match ov {
        \\        Ok(vs) => Ok(vs.append(""))
        \\        Err(Missing) => Ok([""])
        \\    }))
        \\        .get("v")
        \\        .ok_or([])
        \\        .len()
        \\
        \\main = count(["v", "v", "v"])
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        // The loop's iteration method names the element record only through
        // the iterator type's argument. The record's row is open inside
        // `sum_x`, so Boxy reads its descriptor from the method's evidence,
        // which must describe that type-argument position of the signature.
        .name = "open record named only through an iterator's type argument is read through the method evidence",
        .source =
        \\{
        \\    sum_x = |points| {
        \\        var $x = 0.I64
        \\        for point in points {
        \\            $x = $x + point.x
        \\        }
        \\        $x
        \\    }
        \\    sum_x([{ x: 1, y: 2 }, { x: 30, y: 40 }])
        \\}
        ,
        .expected = .{ .inspect_str = "31" },
    },
    .{
        // https://github.com/roc-lang/roc/issues/12624
        // `run`'s scheme reads `exec`'s result as an anonymous tag union, and
        // the callback's `?` lifts it into `Try` at this call. The `Ok`
        // payload's `trim` dispatch is left to the callable, so its evidence
        // path's tag step reaches the `Try` and must read its backing.
        .name = "issue 12624: callable-derived evidence path reads a Try lifted from the scheme's tag union",
        .source_kind = .module,
        .source =
        \\run = |exec| {
        \\    match exec("a") {
        \\        Ok(output) => Ok(output.trim())
        \\        Err(e) => Err("${Str.inspect(e)}")
        \\    }
        \\}
        \\
        \\main = match run(|_s| {
        \\    _ = Err(Boom)?
        \\    crash "unreachable"
        \\}) {
        \\    Ok(_) => "ok"
        \\    Err(msg) => msg
        \\}
        ,
        .expected = .{ .inspect_str = "\"Boom\"" },
    },
    .{
        // Checking orders a scheme's evidence by its walk of the scheme's row
        // chains, so `p.y`, read first, puts `y`'s `is_eq` ahead of `x`'s
        // `trim`. Boxy pairs each signature dictionary group with its own
        // checked slot rather than its position in the label-sorted
        // signature.
        .name = "dictionary groups read their checked evidence slot when the row reads fields out of label order",
        .source =
        \\{
        \\    run = |p| if p.y == "" p.x.trim() else p.y
        \\    run({ x: " b ", y: "" })
        \\}
        ,
        .expected = .{ .inspect_str = "\"b\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/12878
        // `same(Ok(found))` constructs no error tags, so the call's own error
        // row is closed and empty, and `get`'s composed `?` result widens it
        // to `[Missing]`. `same`'s error row is the variable its argument
        // shares, so the call keeps its own row rather than requesting
        // `same` at the wider one.
        .name = "issue 12878: call to a template whose result row its argument shares keeps its own row under a ? result",
        .source_kind = .module,
        .source =
        \\same : Try(ok, err) -> Try(ok, err)
        \\same = |result| result
        \\
        \\get = |text| {
        \\    found = (if text == "" Err(Missing) else Ok(text))?
        \\    same(Ok(found))
        \\}
        \\
        \\main = (get("a"), get(""))
        ,
        .expected = .{ .inspect_str = "(Ok(\"a\"), Err(Missing))" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/12997
        // `"kept"` has the type `child`, which constructing the generalized
        // local `|_parent| "kept"` fixes, so that construction is a literal
        // argument root's edge. The root converts the literal at the edge
        // and evaluates none of the lambda that owns it.
        .name = "issue 12997: literal argument root on a nested generalized lambda's construction evaluates none of the lambda",
        .source_kind = .module,
        .source =
        \\wrap : { get : parent -> child } -> Str
        \\wrap = |_config| "x"
        \\
        \\build : U64 -> { render : U64 -> Str }
        \\build = |_n| { render: |_| wrap({ get: |_parent| "kept" }) }
        \\
        \\main = (build(1).render)(1)
        ,
        .expected = .{ .inspect_str = "\"x\"" },
    },
    .{
        // repro for https://github.com/roc-lang/roc/issues/12997
        .name = "issue 12997: literal argument root on a nested generalized lambda's construction inside a tuple",
        .source_kind = .module,
        .source =
        \\wrap : { get : parent -> child } -> Str
        \\wrap = |_config| "x"
        \\
        \\build : U64 -> ((U64 -> Str), U64)
        \\build = |n| (|_| wrap({ get: |_parent| "kept" }), n)
        \\
        \\main = {
        \\    (f, _) = build(1)
        \\    f(1)
        \\}
        ,
        .expected = .{ .inspect_str = "\"x\"" },
    },
    .{
        // A function definition under a non-function annotation whose where
        // clause constrains an introduced variable generalizes by its
        // right-hand side, so the rejected binding's scheme quantifies the
        // requirement-carrying variable; the polymorphic value report retires
        // the binding instead of publishing a constant root at that scheme.
        .name = "polymorphic value report retires a lambda binding annotated with a record extension (lss)",
        .source_kind = .module,
        .source =
        \\f : {..a} where [a.g : a -> Str]
        \\f = |_v| _v
        \\
        \\main = f
        ,
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .lss,
    },
    .{
        // A function definition under a non-function annotation whose where
        // clause constrains an introduced variable generalizes by its
        // right-hand side, so the rejected binding's scheme quantifies the
        // requirement-carrying variable; the polymorphic value report retires
        // the binding instead of publishing a constant root at that scheme.
        .name = "polymorphic value report retires a lambda binding annotated with a record extension (boxy)",
        .source_kind = .module,
        .source =
        \\f : {..a} where [a.g : a -> Str]
        \\f = |_v| _v
        \\
        \\main = f
        ,
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        // A function definition under a non-function annotation whose where
        // clause constrains an introduced variable generalizes by its
        // right-hand side, so the rejected binding's scheme quantifies the
        // requirement-carrying variable; the polymorphic value report retires
        // the binding instead of publishing a constant root at that scheme.
        .name = "polymorphic value report retires a lambda binding annotated with a list item (lss)",
        .source_kind = .module,
        .source =
        \\f : List(a) where [a.g : a -> Str]
        \\f = |_v| _v
        \\
        \\main = f
        ,
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .lss,
    },
    .{
        // A function definition under a non-function annotation whose where
        // clause constrains an introduced variable generalizes by its
        // right-hand side, so the rejected binding's scheme quantifies the
        // requirement-carrying variable; the polymorphic value report retires
        // the binding instead of publishing a constant root at that scheme.
        .name = "polymorphic value report retires a lambda binding annotated with a list item (boxy)",
        .source_kind = .module,
        .source =
        \\f : List(a) where [a.g : a -> Str]
        \\f = |_v| _v
        \\
        \\main = f
        ,
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        // A function definition under a non-function annotation whose where
        // clause constrains an introduced variable generalizes by its
        // right-hand side, so the rejected binding's scheme quantifies the
        // requirement-carrying variable; the polymorphic value report retires
        // the binding instead of publishing a constant root at that scheme.
        .name = "polymorphic value report retires a lambda binding annotated with a record field (lss)",
        .source_kind = .module,
        .source =
        \\f : { x : a } where [a.g : a -> Str]
        \\f = |_v| _v
        \\
        \\main = f
        ,
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .lss,
    },
    .{
        // A function definition under a non-function annotation whose where
        // clause constrains an introduced variable generalizes by its
        // right-hand side, so the rejected binding's scheme quantifies the
        // requirement-carrying variable; the polymorphic value report retires
        // the binding instead of publishing a constant root at that scheme.
        .name = "polymorphic value report retires a lambda binding annotated with a record field (boxy)",
        .source_kind = .module,
        .source =
        \\f : { x : a } where [a.g : a -> Str]
        \\f = |_v| _v
        \\
        \\main = f
        ,
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        // A function definition under a non-function annotation whose where
        // clause constrains an introduced variable generalizes by its
        // right-hand side, so the rejected binding's scheme quantifies the
        // requirement-carrying variable; the polymorphic value report retires
        // the binding instead of publishing a constant root at that scheme.
        .name = "polymorphic value report retires a lambda binding annotated with a tag union extension (lss)",
        .source_kind = .module,
        .source =
        \\f : [A, ..a] where [a.g : a -> Str]
        \\f = |_v| _v
        \\
        \\main = f
        ,
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .lss,
    },
    .{
        // A function definition under a non-function annotation whose where
        // clause constrains an introduced variable generalizes by its
        // right-hand side, so the rejected binding's scheme quantifies the
        // requirement-carrying variable; the polymorphic value report retires
        // the binding instead of publishing a constant root at that scheme.
        .name = "polymorphic value report retires a lambda binding annotated with a tag union extension (boxy)",
        .source_kind = .module,
        .source =
        \\f : [A, ..a] where [a.g : a -> Str]
        \\f = |_v| _v
        \\
        \\main = f
        ,
        .expected = .{ .problem_and_crash = {} },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        // Each helper reads only some fields of the record it gets, so the
        // lists, strings and tags in the others are never stored there, and a
        // list only asked for its length is stored without its items.
        .name = "issue 13702: helpers that never read some fields of the record they get (lss)",
        .source_kind = .module,
        .source =
        \\Rec : { a : List(U64), b : List(U64), t : Str, c : [None, Some(List(U64))], n : U64 }
        \\
        \\Outer : { rec : Rec, n : U64 }
        \\
        \\list : U64 -> List(U64)
        \\list = |n| [n, n + 1, n + 2]
        \\
        \\# Recursive, so they stay calls. Each reads only part of its record.
        \\push : Rec, U64 -> List(U64)
        \\push = |r, k| if k == 0 r.a.append(r.n) else push(r, k - 1)
        \\
        \\count : Rec, U64 -> U64
        \\count = |r, k| if k == 0 r.b.len() + r.n else count(r, k - 1)
        \\
        \\text : Rec, U64 -> Str
        \\text = |r, k| if k == 0 r.t.concat("!") else text(r, k - 1)
        \\
        \\even : Outer, U64 -> U64
        \\even = |o, k| if k == 0 o.n else odd(o.rec, k - 1)
        \\
        \\odd : Rec, U64 -> U64
        \\odd = |r, k| if k == 0 r.b.len() else even({ rec: r, n: k }, k - 1)
        \\
        \\size : List(U64), U64 -> U64
        \\size = |l, k| if k == 0 l.len() else size(l, k - 1)
        \\
        \\# Every helper gets the record after some of its lists were updated.
        \\step : Outer, U64 -> Outer
        \\step = |o, k| if k == 0 o else {
        \\    r = o.rec
        \\    b = r.b.append(k)
        \\    n = count({ ..r, n: k }, 1)
        \\    a = push({ ..r, b, n: n }, 1)
        \\    b2 = b.append(even({ rec: { ..r, b }, n: k }, 3))
        \\    t = text({ ..r, a, b: b2 }, 1)
        \\    c = match r.c {
        \\        None => Some([k])
        \\        Some(l) => if k == 2 None else Some(l.append(size(b2, 1)))
        \\    }
        \\    step({ rec: { a, b: b2, t, c, n }, n: o.n + size(r.b, 1) }, k - 1)
        \\}
        \\
        \\main = {
        \\    rec = { a: list(0), b: list(10), t: "a string that is stored on the heap", c: None, n: 0 }
        \\    step({ rec, n: 0 }, 5)
        \\}
        ,
        .expected = .{ .inspect_str = "{ n: 35, rec: { a: [0, 1, 2, 8, 9, 10, 11, 12], b: [10, 11, 12, 5, 4, 4, 6, 3, 8, 2, 10, 1, 12], c: Some([1]), n: 12, t: \"a string that is stored on the heap!!!!!\" } }" },
        .specialization_strategy = .lss,
    },
    .{
        // Each helper reads only some fields of the record it gets, so the
        // lists, strings and tags in the others are never stored there, and a
        // list only asked for its length is stored without its items.
        .name = "issue 13702: helpers that never read some fields of the record they get (boxy)",
        .source_kind = .module,
        .source =
        \\Rec : { a : List(U64), b : List(U64), t : Str, c : [None, Some(List(U64))], n : U64 }
        \\
        \\Outer : { rec : Rec, n : U64 }
        \\
        \\list : U64 -> List(U64)
        \\list = |n| [n, n + 1, n + 2]
        \\
        \\# Recursive, so they stay calls. Each reads only part of its record.
        \\push : Rec, U64 -> List(U64)
        \\push = |r, k| if k == 0 r.a.append(r.n) else push(r, k - 1)
        \\
        \\count : Rec, U64 -> U64
        \\count = |r, k| if k == 0 r.b.len() + r.n else count(r, k - 1)
        \\
        \\text : Rec, U64 -> Str
        \\text = |r, k| if k == 0 r.t.concat("!") else text(r, k - 1)
        \\
        \\even : Outer, U64 -> U64
        \\even = |o, k| if k == 0 o.n else odd(o.rec, k - 1)
        \\
        \\odd : Rec, U64 -> U64
        \\odd = |r, k| if k == 0 r.b.len() else even({ rec: r, n: k }, k - 1)
        \\
        \\size : List(U64), U64 -> U64
        \\size = |l, k| if k == 0 l.len() else size(l, k - 1)
        \\
        \\# Every helper gets the record after some of its lists were updated.
        \\step : Outer, U64 -> Outer
        \\step = |o, k| if k == 0 o else {
        \\    r = o.rec
        \\    b = r.b.append(k)
        \\    n = count({ ..r, n: k }, 1)
        \\    a = push({ ..r, b, n: n }, 1)
        \\    b2 = b.append(even({ rec: { ..r, b }, n: k }, 3))
        \\    t = text({ ..r, a, b: b2 }, 1)
        \\    c = match r.c {
        \\        None => Some([k])
        \\        Some(l) => if k == 2 None else Some(l.append(size(b2, 1)))
        \\    }
        \\    step({ rec: { a, b: b2, t, c, n }, n: o.n + size(r.b, 1) }, k - 1)
        \\}
        \\
        \\main = {
        \\    rec = { a: list(0), b: list(10), t: "a string that is stored on the heap", c: None, n: 0 }
        \\    step({ rec, n: 0 }, 5)
        \\}
        ,
        .expected = .{ .inspect_str = "{ n: 35, rec: { a: [0, 1, 2, 8, 9, 10, 11, 12], b: [10, 11, 12, 5, 4, 4, 6, 3, 8, 2, 10, 1, 12], c: Some([1]), n: 12, t: \"a string that is stored on the heap!!!!!\" } }" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
};
