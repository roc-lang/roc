app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TryProbe exposing [Shape]

## Box.box and Box.unbox on refcounted, nested, scalar and zero-sized
## payloads.
##
## Boxing a value moves it into exactly one new heap block and releases
## nothing. Unboxing a uniquely owned box allocates nothing, releases
## exactly the box block and hands the payload over unchanged. Unboxing a
## box that is still aliased releases nothing and leaves the alias holding
## the same payload. A boxed box is unwrapped one block at a time. The
## payload description and the reference words come from TryProbe; the
## live allocation count is read immediately before and after every
## measured statement.
Case : { spec : List(U8), shared : Bool, scalar : U64 }

case_gen : Fuzz.Generator(Case)
case_gen = {
	spec: TryProbe.spec_gen,
	shared: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	scalar: Fuzz.u64,
}.Fuzz

Card : { name : Str, tags : List(Str) }

## A record holding a string and a list of strings.
card : Shape(Card)
card = {
	name: "{ name : Str, tags : List(Str) }",
	make: |spec| { name: (TryProbe.text.make)(spec), tags: (TryProbe.words.make)(spec) },
	flat: |r| [r.name].concat(r.tags),
	ref: |spec| (TryProbe.text.ref)(spec).concat((TryProbe.words.ref)(spec)),
	owned: |spec| (TryProbe.text.owned)(spec) + (TryProbe.words.owned)(spec),
	fresh: |n| { name: TryProbe.fresh_str(n), tags: [] },
	fresh_owned: 1,
}

own : Case, U64 -> U64
own = |c, n| if (c.shared) 0 else n

check_box! : Case, Shape(a) => {}
check_box! = |c, shape|
	TryProbe.balanced!(
		"box",
		|| {
			x = TryProbe.fence!((shape.make)(c.spec))
			held = if (c.shared) Ok(x) else Err({})
			before = Star.live_alloc_count!()
			b = Star.measure!("box", || Box.box(x))
			after = Star.live_alloc_count!()
			TryProbe.expect!("box ${shape.name}", (shape.flat)(Box.unbox(b.value)) == (shape.ref)(c.spec), { before, after, stats: b.stats }, 1, 0)
			match held {
				Ok(alias) => TryProbe.held!("box ${shape.name}", (shape.flat)(alias), (shape.ref)(c.spec))
				Err(_) => Star.mark!("unique")
			}
		},
	)

check_unbox! : Case, Shape(a) => {}
check_unbox! = |c, shape|
	TryProbe.balanced!(
		"unbox",
		|| {
			boxed = TryProbe.fence!(Box.box((shape.make)(c.spec)))
			held = if (c.shared) Ok(boxed) else Err({})
			before = Star.live_alloc_count!()
			u = Star.measure!("unbox", || Box.unbox(boxed))
			after = Star.live_alloc_count!()
			matches = (shape.flat)(u.value) == (shape.ref)(c.spec)
			TryProbe.expect!("unbox ${shape.name}", matches, { before, after, stats: u.stats }, 0, own(c, 1))
			match held {
				Ok(alias) => TryProbe.held!("unbox ${shape.name}", (shape.flat)(Box.unbox(alias)), (shape.ref)(c.spec))
				Err(_) => Star.mark!("unique")
			}
			fresh = (shape.flat)((shape.fresh)(c.scalar))
			if fresh != (shape.ref)(c.spec) {
				TryProbe.defect!("mutant:stale payload", fresh == (shape.ref)(c.spec))
			}
		},
	)

## A box inside a box: each unbox releases exactly its own block.
check_nested! : Case, Shape(a) => {}
check_nested! = |c, shape|
	TryProbe.balanced!(
		"nested box",
		|| {
			x = TryProbe.fence!((shape.make)(c.spec))
			before_box = Star.live_alloc_count!()
			outer = Star.measure!("box box", || Box.box(Box.box(x)))
			after_box = Star.live_alloc_count!()
			TryProbe.expect!("box box ${shape.name}", Bool.True, { before: before_box, after: after_box, stats: outer.stats }, 2, 0)
			boxed = outer.value
			held = if (c.shared) Ok(boxed) else Err({})
			before = Star.live_alloc_count!()
			inner = Star.measure!("unbox outer", || Box.unbox(boxed))
			after = Star.live_alloc_count!()
			TryProbe.expect!("unbox outer ${shape.name}", Bool.True, { before, after, stats: inner.stats }, 0, own(c, 1))
			middle = inner.value
			before_inner = Star.live_alloc_count!()
			v = Star.measure!("unbox inner", || Box.unbox(middle))
			after_inner = Star.live_alloc_count!()
			TryProbe.expect!("unbox inner ${shape.name}", (shape.flat)(v.value) == (shape.ref)(c.spec), { before: before_inner, after: after_inner, stats: v.stats }, 0, own(c, 1))
			match held {
				Ok(alias) => TryProbe.held!("nested box ${shape.name}", (shape.flat)(Box.unbox(Box.unbox(alias))), (shape.ref)(c.spec))
				Err(_) => Star.mark!("unique")
			}
		},
	)

## A scalar payload still lives in its own block.
check_scalar! : Case => {}
check_scalar! = |c|
	TryProbe.balanced!(
		"scalar box",
		|| {
			n = c.scalar
			before = Star.live_alloc_count!()
			b = Star.measure!("box U64", || Box.box(n))
			after = Star.live_alloc_count!()
			TryProbe.expect!("box U64", Bool.True, { before, after, stats: b.stats }, 1, 0)
			boxed = b.value
			before_unbox = Star.live_alloc_count!()
			u = Star.measure!("unbox U64", || Box.unbox(boxed))
			after_unbox = Star.live_alloc_count!()
			TryProbe.expect!("unbox U64", u.value == n, { before: before_unbox, after: after_unbox, stats: u.stats }, 0, 1)
			TryProbe.defect!("mutant:off-by-one payload", u.value.plus_wrap(1) == n)
		},
	)

## A zero-sized payload may be boxed without a block, but never with more
## than one, and unboxing releases whatever boxing allocated.
check_empty! : Case => {}
check_empty! = |_c|
	TryProbe.balanced!(
		"empty box",
		|| {
			before = Star.live_alloc_count!()
			b = Star.measure!("box {}", || Box.box({}))
			after = Star.live_alloc_count!()
			blocks = b.stats.allocs
			if blocks > 1 or b.stats.reallocs != 0 {
				crash "Box.box({}) allocated ${blocks.to_str()} blocks (at most one)"
			}
			TryProbe.expect!("box {}", Bool.True, { before, after, stats: b.stats }, blocks, 0)
			boxed = b.value
			before_unbox = Star.live_alloc_count!()
			u = Star.measure!("unbox {}", || Box.unbox(boxed))
			after_unbox = Star.live_alloc_count!()
			TryProbe.expect!("unbox {}", u.value == {}, { before: before_unbox, after: after_unbox, stats: u.stats }, 0, blocks)
			# Shared Box({}) keeps the alias valid and leaves its block (if any) alive.
			shared_b = TryProbe.fence!(Box.box({}))
			alias = shared_b
			u_shared = Star.measure!("unbox shared {}", || Box.unbox(shared_b))
			if u_shared.value != {} or Box.unbox(alias) != {} or u_shared.stats.allocs + u_shared.stats.reallocs != 0 {
				crash "shared Box({}) unbox failed"
			}
		},
	)

## Recursive Box ADT: build and walk without leaks or double-frees.
check_chain! : Case => {}
check_chain! = |c|
	TryProbe.balanced!(
		"recursive box",
		|| {
			depth = c.spec.len()
			chain = build_chain(depth)
			expected_sum = depth * (depth.minus_saturated(1)) // 2
			sum = walk_chain(chain)
			if sum != expected_sum {
				crash "recursive Box chain sum: expected ${expected_sum.to_str()}, got ${sum.to_str()}"
			}
		},
	)

run! : Case, Shape(a) => {}
run! = |c, shape| {
	check_box!(c, shape)
	check_unbox!(c, shape)
	check_nested!(c, shape)
}

test! : Case => Fuzz.Outcome
test! = |c| {
	if c.spec.len() > 5 {
		return Fuzz.reject
	}
	run!(c, TryProbe.text)
	run!(c, TryProbe.words)
	run!(c, TryProbe.nested)
	run!(c, card)
	check_scalar!(c)
	check_empty!(c)
	check_chain!(c)
	# The case stays owned here until every check is done, so no check's
	# baseline sees its blocks released by an early last use.
	kept = TryProbe.fence!(c)
	if kept.spec.len() > 5 {
		crash "the case grew while the runs borrowed it"
	}
	if c.spec.any(|b| b % 40 > 23) {
		Star.mark!("heap payload")
	}
	if c.spec.is_empty() {
		Star.mark!("empty payload")
	}
	Fuzz.keep
}

cases : List((Str, Case))
cases = [
	("empty unique", { spec: [], shared: Bool.False, scalar: 0 }),
	("empty shared", { spec: [], shared: Bool.True, scalar: 18446744073709551615 }),
	("inline unique", { spec: [3, 5, 23], shared: Bool.False, scalar: 1 }),
	("heap unique", { spec: [24, 39, 30], shared: Bool.False, scalar: 7 }),
	("heap shared", { spec: [24, 0, 39, 2, 64], shared: Bool.True, scalar: 9223372036854775808 }),
	("single heap word shared", { spec: [63], shared: Bool.True, scalar: 42 }),
]

property = Fuzz.target_with!({
	name: "elemsBox",
	examples: cases.map(|(name, value)| Fuzz.example({ name, revision: "1", make: || value })),
	generator: case_gen,
	test!,
	show: Str.inspect,
}).with_goals([
	"box",
	"unbox",
	"box box",
	"unbox outer",
	"unbox inner",
	"box U64",
	"unbox U64",
	"box {}",
	"unbox {}",
	"shared",
	"unique",
	"heap payload",
	"empty payload",
	"mutant:extra call",
	"mutant:skipped call",
	"mutant:leaked payload",
	"mutant:double release",
	"mutant:alias write",
	"mutant:stale payload",
	"mutant:off-by-one payload",
])

Chain := [Nil, Cons(U64, Box(Chain))]

build_chain : U64 -> Chain
build_chain = |n| {
	var $cur = Chain.Nil
	var $i = 0.U64
	while $i < n {
		$cur = Chain.Cons($i, Box.box($cur))
		$i = $i + 1
	}
	$cur
}

walk_chain : Chain -> U64
walk_chain = |chain| {
	var $cur = chain
	var $sum = 0.U64
	while Bool.True {
		match $cur {
			Nil => break
			Cons(v, rest) => {
				$sum = $sum.plus_wrap(v)
				$cur = Box.unbox(rest)
			}
		}
	}
	$sum
}

target = Star.suite([
	property,
	Bench.workload({
		name: "build Box chain",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup: |n| n,
		run: build_chain,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "walk Box chain",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup: build_chain,
		run: walk_chain,
		max_growth: Linear,
	}),
])
