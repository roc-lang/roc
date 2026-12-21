app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import PullTrace
import PullStream
import OraclePolicy

Case : { items : List(Str), layers : U8, pulls : U8, known : Bool }

generator : Fuzz.Generator(Case)
generator = {
	items: PullTrace.items,
	layers: Fuzz.u8_in(0, 3),
	pulls: Fuzz.u8,
	known: Fuzz.map(Fuzz.u8, |n| n % 2 == 0),
}.Fuzz

## Alternate transforms so that a change in evaluation order is observable.
wrap : Stream(Str), U8, Bool, Bool -> Stream(Str)
wrap = |stream, layers, bang, trace|
	if layers == 0 {
		stream
	} else {
		layer = Stream.map(
			stream,
			|s| {
				if trace {
					Star.mark!("transform")
				}
				if (bang) "${s}!" else "${s}?"
			},
		)
		wrap(layer, layers - 1, !bang, trace)
	}

Verdict : [Correct, PulledTooFar, LostItems, ChangedItems, WrongEnd, OverBudget]

Observation : { values : List(Str), done : Bool }

judge : Observation, Observation, U64, U64 -> Verdict
judge = |expected, observed, allocations, bytes| {
	count = expected.values.len()
	# A pull creates step closures for up to four transforms, a formatted
	# index and at most three one-byte extensions of a bounded payload.
	if allocations > 32 * count + 24 or bytes > 6144 * count + 2048 {
		return OverBudget
	}
	if observed.values.len() > count {
		return PulledTooFar
	}
	if observed.values.len() < count {
		return LostItems
	}
	if observed.values != expected.values {
		return ChangedItems
	}
	if (observed.done == expected.done) Correct else WrongEnd
}

drive! : Stream(Str), U64 => Observation
drive! = |stream, limit| {
	var $rest = stream
	var $values = []
	while $values.len() < limit {
		match Stream.next!($rest) {
			One({ item, rest }) => {
				$values = $values.append(item)
				$rest = rest
			}
			Skip(_) => crash "mapped custom stream produced a skip"
			Done => return { values: $values, done: Bool.True }
		}
	}
	{ values: $values, done: Bool.False }
}

check! : Case => {}
check! = |case| {
	{ items, known, layers, pulls } = case
	hint = if (known) Ok(items.len()) else Err(Unknown)
	limit = pulls.to_u64()
	count = U64.min(limit, items.len())
	done = limit > items.len()
	# Model the suffix independently of the recursive wrapper.
	suffixes = if (known) ["", "!", "!?", "!?!"] else ["", "?", "?!", "?!?"]
	suffix = suffixes.get(layers.to_u64()) ?? crash "invalid layers"
	raw = items.take_first(count).map_with_index(|s, i| "${i.to_str()}:${s}")
	expected = { values: raw.map(|s| s.concat(suffix)), done }

	# Both constructing a pipeline and reading its hint must be lazy.
	build = Star.measure!(
		"build",
		|| {
			Star.forbidden!("advance")
			Star.forbidden!("transform")
			source = PullStream.source({ items, hint })
			indexed = Stream.map(source, |v| "${v.index.to_str()}:${v.value}")
			mapped = wrap(indexed, layers, known, Bool.True)
			if Stream.len_if_known(source) != hint or Stream.len_if_known(mapped) != hint {
				crash "map changed the size hint"
			}
			mapped
		},
	)
	if OraclePolicy.lss_violated(build.stats.allocs + build.stats.reallocs > 16 or build.stats.requested_bytes > 2048) {
		crash "building a lazy stream exceeded its fixed-size budget"
	}
	result = Star.measure!(
		"drive",
		|| {
			Star.count!("advance", count + (if (done) 1 else 0))
			Star.count!("transform", count * layers.to_u64())
			drive!(build.value, limit)
		},
	)
	failure = judge(expected, result.value, OraclePolicy.measured_allocations(result.stats.allocs + result.stats.reallocs), OraclePolicy.measured_allocations(result.stats.requested_bytes))
	if failure != Correct {
		crash "mapped stream ${Str.inspect(failure)}: ${Str.inspect(expected)}, ${Str.inspect(result)}"
	}
	if count == 0 and !done {
		Star.mark!("unpulled")
	}
	if count < items.len() {
		next = items.get(count) ?? crash "nonempty tail"
		extra = "${count.to_str()}:${next}${suffix}"
		if judge(expected, { values: expected.values.append(extra), done }, 0, 0) != PulledTooFar {
			crash "an extra pull went undetected"
		}
		Star.mark!("mutant:extra pull")
	}
	if count > 0 and layers > 0 {
		if judge(expected, { values: raw, done }, 0, 0) != ChangedItems {
			crash "skipped mapping went undetected"
		}
		Star.mark!("mutant:skip map")
	}
	if done {
		if judge(expected, { values: expected.values, done: Bool.False }, 0, 0) != WrongEnd {
			crash "missing end of stream went undetected"
		}
		Star.mark!("mutant:missing Done")
	}
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.layers > 3 {
		return Fuzz.reject
	}
	PullTrace.exercise!(case.items, || check!(case))
}

property = Fuzz.target_with!({
	name: "streamCustomLazyMap",
	generator,
	test!,
	show: Str.inspect,
	examples: [
		("empty", [], 0.U8, 1.U8, Bool.True),
		("zero demand", PullTrace.sample, 3, 0, Bool.True),
		("one pull", PullTrace.sample, 1, 1, Bool.False),
		("short circuit", PullTrace.sample, 2, 3, Bool.True),
		("exact demand", PullTrace.sample, 3, 5, Bool.False),
		("drive to Done", PullTrace.sample, 3, 255, Bool.True),
		("wide elements", List.repeat(Str.repeat("🦆", 64), 80), 3, 81, Bool.False),
	].map(|(name, items, layers, pulls, known)| Fuzz.example({ name, revision: "1", make: || { items, layers, pulls, known } })),
}).with_goals(["build", "drive", "advance", "transform", "unpulled", "mutant:extra pull", "mutant:skip map", "mutant:missing Done"])

target = Star.suite([
	property,
	Bench.workload!({
		name: "three lazy maps",
		cases: PullTrace.sizes,
		setup!: |n| {
			source = PullStream.untraced({ items: List.repeat("abc", n), hint: Ok(n) })
			wrap(Stream.map(source, |v| v.value), 3, Bool.True, Bool.False)
		},
		run!: Stream.collect!,
		max_growth: Linear,
	}),
])
