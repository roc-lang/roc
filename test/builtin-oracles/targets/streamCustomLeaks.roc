app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import PullTrace
import OraclePolicy

## Allocation balance for `Stream.custom` (roc-lang/roc#11695) with
## heap-backed state and items. Each scenario must release everything it
## allocated once its result is dropped:
## - `collect!` of a finite source,
## - an infinite `Err(Unknown)` source abandoned after `pulls` steps,
## - a source that yields an error item paired with a terminal state
##   (the PR's documented way to release a resource early), then is drained.
Case : { items : List(Str), pulls : U8, fail_at : U8, known : Bool }

case_gen : Fuzz.Generator(Case)
case_gen = |state0| {
	{ value: items, state: s1 } = PullTrace.items(state0)
	{ value: pulls, state: s2 } = Fuzz.u8(s1)
	{ value: fail_at, state: s3 } = Fuzz.u8(s2)
	{ value: flag, state: s4 } = Fuzz.u8(s3)
	{ value: { items, pulls, fail_at, known: flag % 2 == 0 }, state: s4 }
}

Src : [Open({ items : List(Str), index : U64 }), Closed]

finite : List(Str), Bool -> Stream(Str)
finite = |items, known|
	Stream.custom(
		{ items, index: 0 },
		if (known) Ok(items.len()) else Err(Unknown),
		|{ items: xs, index }| match xs.get(index) {
			Ok(value) => Ok((value, { items: xs, index: index + 1 }))
			Err(_) => Err(NoMore)
		},
	)

infinite : List(Str) -> Stream(Str)
infinite = |items|
	Stream.custom(
		items,
		Err(Unknown),
		|xs| {
			next = xs.append("x${xs.len().to_str()}")
			Ok((Str.join_with(xs.take_last(2), ","), next))
		},
	)

failing : List(Str), U64 -> Stream(Try(Str, [SourceFailed(U64)]))
failing = |items, fail_at|
	Stream.custom(
		Open({ items, index: 0 }),
		Err(Unknown),
		|src| match src {
			Closed => Err(NoMore)
			Open({ items: xs, index }) =>
				if index == fail_at {
					Ok((Err(SourceFailed(index)), Closed))
				} else {
					match xs.get(index) {
						Ok(value) => Ok((Ok(value), Open({ items: xs, index: index + 1 })))
						Err(_) => Err(NoMore)
					}
				}
		},
	)

drop_after! : Stream(Str), U64 => List(Str)
drop_after! = |stream, limit| {
	var $rest = stream
	var $out = []
	while $out.len() < limit {
		match Stream.next!($rest) {
			One({ item, rest }) => {
				$rest = rest
				$out = $out.append(item)
			}
			Skip(_) => crash "custom source unexpectedly skipped"
			Done => break
		}
	}
	$out
}

Failure : [Correct, Retained, ChangedOutput, ExcessBytes, TooManyAllocs]

balance : U64, U64 -> Failure
balance = |before, after| if (after > before) Retained else Correct

## Capture a separate baseline for each scenario. Release its output
## before consulting the allocator, including on early termination.
balanced! : (() => {}) => {}
balanced! = |exercise!| {
	before = Star.live_alloc_count!()
	exercise!()
	if balance(before, Star.live_alloc_count!()) != Correct {
		crash "custom source retained allocations after its result was dropped"
	}
}

judge : Bool, Star.Stats, U64, U64 -> Failure
judge = |equal, cost, count, state_len| {
	if !equal {
		return ChangedOutput
	}
	if cost.allocs + cost.reallocs > 24 * count + 16 {
		return TooManyAllocs
	}
	# The infinite producer appends to a growing list retained by the
	# previous step. Allow one copy of that list per advance. The other
	# producers retain their input unchanged and pay only per-step costs.
	if cost.requested_bytes > 2048 + count * (2048 + 32 * state_len) {
		return ExcessBytes
	}
	Correct
}

check_cost! : Bool, Star.Stats, U64, U64 => {}
check_cost! = |equal, cost, count, state_len| {
	checked_cost = {
		..cost,
		allocs: OraclePolicy.measured_allocations(cost.allocs),
		reallocs: OraclePolicy.measured_allocations(cost.reallocs),
		requested_bytes: OraclePolicy.measured_allocations(cost.requested_bytes),
	}
	reason = judge(equal, checked_cost, count, state_len)
	if reason != Correct {
		crash "stream output: ${Str.inspect(reason)} with ${Str.inspect(cost)}"
	}
}

## Independently compute the pair used for each infinite-source emission.
## No growing list is needed in this model.
infinite_items : List(Str), U64 -> List(Str)
infinite_items = |items, limit| {
	n = items.len()
	element = |k| if (k < n) (items.get(k) ?? crash "index") else "x${k.to_str()}"
	var $out = []
	for i in (0.U64).until(limit) {
		size = n + i
		value = when_size(size, element)
		$out = $out.append(value)
	}
	$out
}

when_size : U64, (U64 -> Str) -> Str
when_size = |size, element|
	if size == 0 {
		""
	} else if size == 1 {
		element(0)
	} else {
		"${element(size - 2)},${element(size - 1)}"
	}

check! : Case => {}
check! = |case| {
	{ items, pulls, fail_at, known } = case
	n = items.len()
	limit = pulls.to_u64()
	fail = fail_at.to_u64()
	balanced!(
		|| {
			before = Star.live_alloc_count!()
			stream = finite(items, known)
			out = Star.measure!("finite", || Stream.collect!(stream))
			# Keep a real heap-backed result alive through this observation.
			# The enclosing balance check then verifies the same run after drop.
			during = Star.live_alloc_count!()
			check_cost!(out.value == items, out.stats, n, 0)
			if n > 0 {
				if balance(before, during) != Retained {
					crash "an un-released result went undetected"
				}
				Star.mark!("mutant:retained result")
			}
		},
	)
	balanced!(
		|| {
			stream = finite(items, known)
			out = Star.measure!("early drop", || drop_after!(stream, limit))
			wanted = items.take_first(limit)
			check_cost!(out.value == wanted, out.stats, wanted.len(), 0)
			if limit < n {
				if judge(out.value.append("extra") == wanted, out.stats, wanted.len(), 0) != ChangedOutput {
					crash "an extra pull went undetected"
				}
				Star.mark!("mutant:extra pull")
			}
		},
	)
	balanced!(
		|| {
			stream = infinite(items)
			out = Star.measure!("infinite", || drop_after!(stream, limit))
			check_cost!(out.value == infinite_items(items, limit), out.stats, limit, n + limit)
		},
	)
	balanced!(
		|| {
			stream = failing(items, fail)
			out = Star.measure!("terminal error", || Stream.collect!(stream))
			successes = items.take_first(fail).map(|s| Ok(s))
			expected = if (fail <= n) successes.append(Err(SourceFailed(fail))) else successes
			check_cost!(out.value == expected, out.stats, expected.len(), 0)
			if fail <= n {
				if judge(out.value.drop_last(1) == expected, out.stats, expected.len(), 0) != ChangedOutput {
					crash "a dropped terminal error went undetected"
				}
				Star.mark!("mutant:lost error")
				if fail == n {
					Star.mark!("failure at end")
				}
			} else {
				Star.mark!("no failure")
			}
		},
	)
}

test! : Case => Fuzz.Outcome
test! = |case| PullTrace.exercise!(case.items, || check!(case))

property = Fuzz.target_with!({
	examples: [
		("empty", [], 0.U8, 0.U8, Bool.True),
		("abandon before first pull", PullTrace.sample, 0, 0, Bool.False),
		("one step", PullTrace.sample, 1, 1, Bool.True),
		("midstream failure", PullTrace.sample, 3, 3, Bool.False),
		("error at end", PullTrace.sample, 5, 5, Bool.True),
		("no error", PullTrace.sample, 12, 8, Bool.False),
		("growing state", List.repeat(Str.repeat("🦆", 64), 80), 255, 255, Bool.True),
	].map(|(name, items, pulls, fail_at, known)| Fuzz.example({ name, revision: "1", make: || { items, pulls, fail_at, known } })),
	name: "streamCustomLeaks",
	generator: case_gen,
	test!,
	show: Str.inspect,
}).with_goals(["finite", "early drop", "infinite", "terminal error", "mutant:retained result", "mutant:extra pull", "mutant:lost error", "failure at end", "no failure"])

target = Star.suite([
	property,
	Bench.workload!({
		name: "release after terminal error",
		cases: PullTrace.sizes,
		setup!: |n| failing(List.repeat(Str.repeat("abc", 12), n), n),
		run!: Stream.collect!,
		max_growth: Linear,
	}),
])
