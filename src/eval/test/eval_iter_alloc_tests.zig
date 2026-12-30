//! Zero-allocation gate for Iter.
//!
//! Every iterator case asserts `max_allocations = 0`: a statically-known
//! iterator chain must perform ZERO heap allocations, regardless of how it is
//! consumed. Range sources are used deliberately—a range's state is two
//! integers, so there is no list-build allocation to confound the measurement;
//! any allocation is the iterator machinery itself.
//!
//! The observed output is a static string literal chosen by comparing the
//! iterator's computed value to its expected value ("ok" iff correct). String
//! literals are compile-time constants, so the observation itself allocates
//! nothing—the iterator's fold is the only possible allocator. This is
//! confirmed by the two canary cases below, which must be GREEN (0 allocations).
//!
//! The iterator cases are RED on the recursive-nominal representation (the
//! iterator boxes a successor state per step). They turn GREEN only when the
//! internal representation carries a statically-known chain by value.
//! `allocations_at_most` counts cumulative roc_alloc/roc_realloc, so a per-step
//! allocate/free loop is caught even though it leaves the live heap near zero.

const TestCase = @import("parallel_runner.zig").TestCase;

/// Eval test cases that require statically-known Iter chains to run without
/// heap allocation.
pub const tests = [_]TestCase{
    // --- Canaries: prove the observation pattern (literal + arithmetic +
    // branch) allocates nothing, so a nonzero count is the iterator's fault. ---
    .{
        .name = "iter alloc canary: bare string literal is zero-alloc",
        .source = "\"ok\"",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc canary: arithmetic and branch to a literal is zero-alloc",
        .source = "if 2.U64 + 1 == 3 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },

    // --- Expression sources: base + single adapters over a range ---
    .{
        .name = "iter alloc: range fold is zero-alloc",
        .source = "if Iter.fold((0.U64..<5).iter(), 0.U64, |a, b| a + b) == 10 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: reversed range fold is zero-alloc",
        .source = "if Iter.fold((0.U64..<5).iter_rev(), 0.U64, |a, b| a * 10 + b) == 43210 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: float range fold is zero-alloc",
        .source = "if Iter.fold((0.0.F64..<5.0.F64).iter(), 0.0.F64, |a, b| a + b) == 10.0 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range map fold is zero-alloc",
        .source = "if Iter.fold(Iter.map((0.U64..<5).iter(), |n| n + 1), 0.U64, |a, b| a + b) == 15 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range with_index fold is zero-alloc",
        .source = "if Iter.fold(Iter.with_index((10.U64..<15).iter()), 0.U64, |a, (i, n)| a + i * n) == 130 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        // `with_index` numbers only YIELDED items: the `keep_if` source feeds it
        // `Skip`s, which it forwards without advancing the counter. The fold
        // packs each (index, item) pair positionally, so indices 3,4,5 (counting
        // skips) would read 334455 instead of 31425.
        .name = "iter alloc: keep_if with_index fold indexes yielded items and is zero-alloc",
        .source = "if Iter.fold(Iter.with_index(Iter.keep_if((0.U64..<6).iter(), |n| n > 2)), 0.U64, |a, (i, n)| a * 100 + i * 10 + n) == 31425 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range step_by fold is zero-alloc",
        .source = "if Iter.fold(Iter.step_by((0.U64..<6).iter(), 2), 0.U64, |a, b| a + b) == 6 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range keep_if fold is zero-alloc",
        .source = "if Iter.fold(Iter.keep_if((0.U64..<6).iter(), |n| n > 2), 0.U64, |a, b| a + b) == 12 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range drop_if fold is zero-alloc",
        .source = "if Iter.fold(Iter.drop_if((0.U64..<6).iter(), |n| n <= 2), 0.U64, |a, b| a + b) == 12 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range take_first fold is zero-alloc",
        .source = "if Iter.fold(Iter.take_first((0.U64..<6).iter(), 3), 0.U64, |a, b| a + b) == 3 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range drop_first fold is zero-alloc",
        .source = "if Iter.fold(Iter.drop_first((0.U64..<6).iter(), 3), 0.U64, |a, b| a + b) == 12 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range concat fold is zero-alloc",
        .source = "if Iter.fold(Iter.concat((0.U64..<3).iter(), (3.U64..<6).iter()), 0.U64, |a, b| a + b) == 15 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range append fold is zero-alloc",
        .source = "if Iter.fold(Iter.append((0.U64..<5).iter(), 5), 0.U64, |a, b| a + b) == 15 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        // concat over a `single` combines two differently-typed iterators by
        // value; `single`'s successor and concat's exhausted first must each
        // keep one monomorphic type, else the chain is un-representable flat.
        .name = "iter alloc: range concat single fold is zero-alloc",
        .source = "if Iter.fold(Iter.concat((0.U64..<3).iter(), Iter.single(9)), 0.U64, |a, b| a + b) == 12 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range single fold is zero-alloc",
        .source = "if Iter.fold(Iter.single(7.U64), 0.U64, |a, b| a + b) == 7 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: empty fold is zero-alloc",
        .source = "if Iter.fold(Iter.empty(), 0.U64, |a, b| a + b) == 0 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: empty concat range fold is zero-alloc",
        .source = "if Iter.fold(Iter.concat(Iter.empty(), (0.U64..<3).iter()), 0.U64, |a, b| a + b) == 3 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range concat empty fold is zero-alloc",
        .source = "if Iter.fold(Iter.concat((0.U64..<3).iter(), Iter.empty()), 0.U64, |a, b| a + b) == 3 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range join_map range fold is zero-alloc",
        .source = "if Iter.fold(Iter.join_map((1.U64..<4).iter(), |n| (0.U64..<n).iter()), 0.U64, |a, b| a * 10 + b) == 1012 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: range join_map single fold is zero-alloc",
        .source = "if Iter.fold(Iter.join_map((1.U64..<4).iter(), |n| Iter.single(n)), 0.U64, |a, b| a * 10 + b) == 123 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: join_map over concat fold is zero-alloc",
        .source = "if Iter.fold(Iter.join_map((1.U64..<3).iter(), |n| Iter.concat((0.U64..<n).iter(), (5.U64..<6).iter())), 0.U64, |a, b| a * 10 + b) == 5015 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: empty list cycle fold is zero-alloc",
        .source = "if Iter.fold([].cycle(), 0.U64, |a, b| a + b) == 0 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: list cycle take_first fold is zero-alloc",
        .source = "if Iter.fold(Iter.take_first([1.U64, 2, 3].cycle(), 10), 0.U64, |a, b| a * 10 + b) == 1231231231 { \"ok\" } else { \"bad\" }",
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },

    // --- `for` loop over an adapter chain. The append step re-feeds its own
    // inner-iterator capture slot with the destructured successor `rest`, so
    // a loop that drops that operand freezes the inner iterator at its head
    // and never terminates. `fold` does not exercise this path, so these
    // `for` cases are the gate for it. ---
    .{
        .name = "iter alloc: range append for-loop is zero-alloc",
        .source =
        \\{
        \\    var sum = 0.U64
        \\    for x in Iter.append((0.U64..<5).iter(), 5) {
        \\        sum = sum + x
        \\    }
        \\    if sum == 15 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: list append append for-loop only allocates base list",
        .source =
        \\{
        \\    base_points = [
        \\        { x: 11.I64, y: 2.I64 }, { x: 13, y: 3 },
        \\        { x: 3, y: 5 }, { x: 11, y: 6 },
        \\        { x: 9, y: 8 }, { x: 5, y: 9 },
        \\        { x: 7, y: 10 }, { x: 5, y: 12 },
        \\    ].iter()
        \\    collision_points = base_points.append({ x: 2, y: 1 }).append({ x: 7, y: 1 })
        \\    var sum = 0.I64
        \\    for { x, y } in collision_points {
        \\        sum = sum + x + y
        \\    }
        \\    if sum == 130 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1, .optimized = true } },
    },
    .{
        .name = "iter alloc: range map for-loop is zero-alloc",
        .source =
        \\{
        \\    var sum = 0.U64
        \\    for x in Iter.map((0.U64..<5).iter(), |n| n + 1) {
        \\        sum = sum + x
        \\    }
        \\    if sum == 15 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: list cycle for-loop with break is zero-alloc",
        .source =
        \\{
        \\    var acc = 0.U64
        \\    var count = 0.U64
        \\    for x in [1.U64, 2, 3].cycle() {
        \\        acc = acc * 10 + x
        \\        count = count + 1
        \\        if count == 10 {
        \\            break
        \\        }
        \\    }
        \\    if acc == 1231231231 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: captured range map folds are zero-alloc",
        .source =
        \\{
        \\    offset = 1.U64
        \\    record = { big: 10.U64, small: 3.U64 }
        \\    small = Iter.fold(Iter.map((0.U64..<5).iter(), |n| n + offset), 0.U64, |a, b| a + b)
        \\    large = Iter.fold(Iter.map((0.U64..<5).iter(), |n| n + record.big + record.small), 0.U64, |a, b| a + b)
        \\    if small == 15 and large == 75 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },
    .{
        .name = "iter alloc: finite deep static map chain is zero-alloc",
        .source =
        \\if Iter.fold(
        \\    Iter.map(
        \\        Iter.map(
        \\            Iter.map(
        \\                Iter.map(
        \\                    Iter.map(
        \\                        Iter.map(
        \\                            Iter.map(
        \\                                Iter.map(
        \\                                    Iter.map(
        \\                                        Iter.map(
        \\                                            (0.U64..<5).iter(),
        \\                                            |n| n + 1,
        \\                                        ),
        \\                                        |n| n + 1,
        \\                                    ),
        \\                                    |n| n + 1,
        \\                                ),
        \\                                |n| n + 1,
        \\                            ),
        \\                            |n| n + 1,
        \\                        ),
        \\                        |n| n + 1,
        \\                    ),
        \\                    |n| n + 1,
        \\                ),
        \\                |n| n + 1,
        \\            ),
        \\            |n| n + 1,
        \\        ),
        \\        |n| n + 1,
        \\    ),
        \\    0.U64,
        \\    |a, b| a + b,
        \\) == 60 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 0 } },
    },

    // Escaping cases (iterator returned / passed / branch-merged) require
    // module-level function definitions, which the runtime allocation path does
    // not support. They are gated statically by `box_box_count == 0` over
    // reachable procs in lir_inline_test.zig ("iter alloc static: …").

    // Behavioral aliasing guard—the allocation gate is INVERTED for this bug.
    // A list held by a live iterator must not be seen as unique: if in-place
    // mutation of the same list fired, it would corrupt the iterator's view AND
    // lower the allocation count (the gate would go greener on a miscompile).
    // Here `it` holds `xs`, so `List.map(xs, ...)` must not mutate `xs` in
    // place; the fold over `it` must observe the original elements. a = sum(xs)
    // = 15, b = sum(2*xs) = 30, result = a*1000 + b = 15030. A wrong `a` (e.g.
    // 30030) means the shared buffer was mutated under the live iterator. This
    // is a correctness assertion, not an allocation one.
    .{
        .name = "iter alloc guard: list held by a live iterator is not mutated in place",
        .source_kind = .module,
        .source =
        \\main : I64
        \\main = {
        \\    xs = [1.I64, 2, 3, 4, 5]
        \\    it = List.iter(xs)
        \\    doubled = List.map(xs, |n| n * 2)
        \\    a = Iter.fold(it, 0.I64, |s, n| s + n)
        \\    b = List.fold(doubled, 0.I64, |s, n| s + n)
        \\    a * 1000 + b
        \\}
        ,
        .expected = .{ .inspect_str = "15030" },
    },
    .{
        .name = "iter alloc guard: list held by a live cycle iterator is not mutated in place",
        .source_kind = .module,
        .source =
        \\main : I64
        \\main = {
        \\    xs = [1.I64, 2, 3, 4, 5]
        \\    it = List.cycle(xs)
        \\    doubled = List.map(xs, |n| n * 2)
        \\    a = Iter.fold(Iter.take_first(it, 8), 0.I64, |s, n| s + n)
        \\    b = List.fold(doubled, 0.I64, |s, n| s + n)
        \\    a * 1000 + b
        \\}
        ,
        .expected = .{ .inspect_str = "21030" },
    },

    // --- .boxy (--opt=dev / --opt=interpreter) integer range constant-closure gate ---
    // Under .boxy, a uniquely owned integer range iterator walked to completion
    // (including a `while $going and $n < limit` flag loop) must reuse step
    // closures in place and allocate only a constant O(1) number of closures,
    // independent of the range length.
    .{
        .name = "iter alloc boxy: flag-loop walk over U8.to allocates constant closures",
        .source =
        \\{
        \\    var $end = 20.U8
        \\    walk = |iter, limit| {
        \\        var $rest = iter
        \\        var $n = 0.U64
        \\        var $going = Bool.True
        \\        while $going and $n < limit {
        \\            match Iter.next($rest) {
        \\                One({ item: _, rest }) => {
        \\                    $n = $n + 1
        \\                    $rest = rest
        \\                }
        \\                Skip({ rest }) => {
        \\                    $rest = rest
        \\                }
        \\                Done => {
        \\                    $going = Bool.False
        \\                }
        \\            }
        \\        }
        \\        $n
        \\    }
        \\    if walk((0.U8).to($end), 100) == 21 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
        .specialization_strategy = .boxy,
    },
    .{
        .name = "iter alloc boxy: flag-loop walk over U8.until allocates constant closures",
        .source =
        \\{
        \\    var $end = 20.U8
        \\    walk = |iter, limit| {
        \\        var $rest = iter
        \\        var $n = 0.U64
        \\        var $going = Bool.True
        \\        while $going and $n < limit {
        \\            match Iter.next($rest) {
        \\                One({ item: _, rest }) => {
        \\                    $n = $n + 1
        \\                    $rest = rest
        \\                }
        \\                Skip({ rest }) => {
        \\                    $rest = rest
        \\                }
        \\                Done => {
        \\                    $going = Bool.False
        \\                }
        \\            }
        \\        }
        \\        $n
        \\    }
        \\    if walk((0.U8).until($end), 100) == 20 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
        .specialization_strategy = .boxy,
    },
    .{
        .name = "iter alloc boxy: flag-loop walk over U8.range_exclusive_to.iter allocates constant closures",
        .source =
        \\{
        \\    var $end = 20.U8
        \\    walk = |iter, limit| {
        \\        var $rest = iter
        \\        var $n = 0.U64
        \\        var $going = Bool.True
        \\        while $going and $n < limit {
        \\            match Iter.next($rest) {
        \\                One({ item: _, rest }) => {
        \\                    $n = $n + 1
        \\                    $rest = rest
        \\                }
        \\                Skip({ rest }) => {
        \\                    $rest = rest
        \\                }
        \\                Done => {
        \\                    $going = Bool.False
        \\                }
        \\            }
        \\        }
        \\        $n
        \\    }
        \\    if walk((0.U8).range_exclusive_to($end).iter(), 100) == 20 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
        .specialization_strategy = .boxy,
    },
    .{
        .name = "iter alloc boxy: Iter.fold over U8.to allocates constant closures",
        .source =
        \\{
        \\    var $end = 20.U8
        \\    if Iter.fold((0.U8).to($end), 0.U64, |a, b| a + b.to_u64()) == 210 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 3 } },
        .specialization_strategy = .boxy,
    },
    .{
        .name = "iter alloc boxy: Iter.fold over U8.until allocates constant closures",
        .source =
        \\{
        \\    var $end = 20.U8
        \\    if Iter.fold((0.U8).until($end), 0.U64, |a, b| a + b.to_u64()) == 190 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 3 } },
        .specialization_strategy = .boxy,
    },
    .{
        .name = "iter alloc boxy: Iter.fold over U8.range_exclusive_to.iter allocates constant closures",
        .source =
        \\{
        \\    var $end = 20.U8
        \\    if Iter.fold((0.U8).range_exclusive_to($end).iter(), 0.U64, |a, b| a + b.to_u64()) == 190 { "ok" } else { "bad" }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 3 } },
        .specialization_strategy = .boxy,
    },
};
