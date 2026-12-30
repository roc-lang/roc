app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

Input : { left : List(U8), right : List(U8) }

Verdict : [Correct, WrongLength, WrongItem]

## Compute every position independently, including the entire suffix.
check : List(a), List(a), List(a) -> Verdict where [a.is_eq : a, a -> Bool]
check = |left, right, actual| {
	if actual.len() != left.len() + right.len() {
		return WrongLength
	}
	var $i = 0
	while $i < actual.len() {
		expected = if ($i < left.len()) left.get($i) else right.get($i - left.len())
		if actual.get($i) != expected {
			return WrongItem
		}
		$i = $i + 1
	}
	Correct
}

## Allow one amortized buffer plus a fixed allowance for the allocation header
## and minimum capacity. A fresh buffer per copied element exceeds both bounds.
in_budget : U64, Star.Stats -> Bool
in_budget = |length, stats| stats.allocs + stats.reallocs <= 1 and stats.requested_bytes <= 128 + 2 * length

copy : List(U8) -> List(U8)
copy = |bytes| bytes.fold(List.with_capacity(bytes.len()), |out, byte| out.append(byte))

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.left.len() > 256 or input.right.len() > 256 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| run_test!(input))
	Fuzz.keep
}

run_test! : Input => {}
run_test! = |{ left, right }| {
	a = copy(left)
	b = copy(right)
	shared = Star.measure!("shared", || left.concat(right))
	if OraclePolicy.lss_violated(!in_budget(a.len() + b.len(), shared.stats)) {
		crash "shared concat used excess storage"
	}
	if check(a, b, shared.value) != Correct {
		crash "wrong concat result"
	}
	if left != a or right != b {
		crash "concat changed a retained operand"
	}
	if a.is_empty() {
		Star.mark!("empty left")
	}
	if b.is_empty() {
		Star.mark!("empty right")
	}

	reserved = copy(a).reserve(b.len())
	copy_of_right = copy(b)
	unique = Star.expect_allocs_at_most!(0, || reserved.concat(copy_of_right))
	if check(a, b, unique) != Correct {
		crash "unique concat returned the wrong items"
	}

	tight = copy(a).release_excess_capacity()
	grown = Star.measure!("growth", || tight.concat(right))
	if !in_budget(a.len() + b.len(), grown.stats) or check(a, b, grown.value) != Correct {
		crash "concat with no spare capacity failed"
	}

	if a.len() >= 3 {
		# Both windows refer to the same buffer and overlap at the middle.
		x = left.drop_first(1)
		y = left.drop_last(1)
		overlap = Star.expect_allocs_at_most!(1, || x.concat(y))
		if check(a.drop_first(1), a.drop_last(1), overlap) != Correct or left != a {
			crash "concat corrupted overlapping windows"
		}
		Star.mark!("overlap")
	}

	# Nest a heap string and the original list to exercise element ownership,
	# plus multi-element List(Str), unique slice, and ZST List({}).
	l = [("heap string retained on the left: ${a.len().to_str()}", left), ("heap string two on left: ${b.len().to_str()}", copy(left))]
	r = [("heap string retained on the right: ${b.len().to_str()}", right), ("heap string two on right: ${a.len().to_str()}", copy(right))]
	nested = Star.expect_allocs_at_most!(1, || l.concat(r))
	if check(l, r, nested) != Correct or left != a or right != b {
		crash "nested concat changed a value"
	}

	str_a = a.map(|byte| "left-elem-${byte.to_str()}-padded-past-small")
	str_b = b.map(|byte| "right-elem-${byte.to_str()}-padded-past-small")
	str_slice_a = str_a.prepend("pad-head-padded-past-small").append("pad-tail-padded-past-small").sublist({ start: 1, len: str_a.len() })
	str_cat = str_slice_a.concat(str_b)
	if check(str_a, str_b, str_cat) != Correct {
		crash "unique-slice List(Str) concat failed"
	}
	zst = List.repeat({}, a.len()).concat(List.repeat({}, b.len()))
	if zst.len() != a.len() + b.len() {
		crash "ZST concat returned wrong length"
	}
	Star.mark!("zst and str slice")

	if !a.is_empty() and !b.is_empty() and a.first() != b.first() {
		if check(a, b, b.concat(a)) != WrongItem {
			crash "swapped operands survived"
		}
		Star.mark!("mutant:reversed")
		if check(a, b, shared.value.drop_last(1)) != WrongLength {
			crash "truncation survived"
		}
		Star.mark!("mutant:truncated")
		if check(a, b, shared.value.set(a.len(), a.first() ?? crash "empty left") ?? crash "no suffix") != WrongItem {
			crash "corrupted suffix survived"
		}
		Star.mark!("mutant:wrong suffix")
	}
	if a.len() >= 32 {
		# Plant a growing sequence of full copies. Observe the result as well
		# as the cost to distinguish an invalid computation from wasted work.
		slow = Star.measure!("repeated copies", || a.fold([], |out, byte| copy(out).append(byte)))
		if slow.value != a or in_budget(a.len(), slow.stats) {
			crash "copy per item survived"
		}
		Star.mark!("mutant:quadratic copies")
	}
}

cases : List(Input)
cases = [
	{ left: [], right: [] },
	{ left: [1], right: [] },
	{ left: [], right: [2, 3] },
	{ left: [1, 2, 3], right: [4, 5] },
	{ left: List.repeat(17, 256), right: List.repeat(31, 129) },
]

property = Fuzz.target_with!({
	name: "listConcat",
	generator: { left: Fuzz.list(Fuzz.u8, 256), right: Fuzz.list(Fuzz.u8, 256) }.Fuzz,
	test!,
	show: Str.inspect,
	examples: cases.map_with_index(|input, i| Fuzz.example({ name: "pair-${i.to_str()}", revision: "1", make: || input })),
}).with_goals(["shared", "growth", "overlap", "empty left", "empty right", "zst and str slice", "mutant:reversed", "mutant:truncated", "mutant:wrong suffix", "mutant:quadratic copies"])

target = Star.suite([
	property,
	Bench.workload({
		name: "concat halves",
		cases: [256, 1024, 4096, 16384, 65536, 262144],
		setup: |n| (List.repeat(1.U8, n), List.repeat(2.U8, n)),
		run: |(a, b)| a.concat(b),
		max_growth: Linear,
	}),
])
