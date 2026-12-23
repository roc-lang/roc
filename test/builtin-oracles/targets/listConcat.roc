app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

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

	empty_receiver_reserved_capacity!(a, b)
	noop_concat_alias_chain!(a)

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

empty_receiver_reserved_capacity! : List(U8), List(U8) => {}
empty_receiver_reserved_capacity! = |a, b| {
	cap = a.len() + b.len() + 8
	b_copy = copy(b)
	receiver = List.with_capacity(cap)
	w = Star.start_measure!("empty receiver concat")
	combined = receiver.concat(b_copy)
	stats = w.finish!()
	if check([], b, combined) != Correct or combined.capacity() != cap {
		crash "List.with_capacity(${cap.to_str()}).concat lost capacity: got ${combined.capacity().to_str()}"
	}
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs != 0) {
		crash "List.with_capacity(${cap.to_str()}).concat allocated: ${Str.inspect(stats)}"
	}
	# Appending up to the preserved capacity must not allocate.
	w_fill = Star.start_measure!("empty receiver fill")
	var $filled = combined
	var $i = b.len()
	while $i < cap {
		$filled = $filled.append(($i % 256).to_u8_wrap())
		$i = $i + 1
	}
	fill_stats = w_fill.finish!()
	if $filled.len() != cap or $filled.capacity() != cap or OraclePolicy.lss_violated(fill_stats.allocs + fill_stats.reallocs != 0) {
		crash "appending into preserved concat capacity allocated: ${Str.inspect(fill_stats)}"
	}
	# Empty right operand also preserves receiver's capacity.
	empty_res = List.with_capacity(cap).concat([])
	if !empty_res.is_empty() or empty_res.capacity() != cap {
		crash "List.with_capacity(${cap.to_str()}).concat([]) lost capacity: ${empty_res.capacity().to_str()}"
	}
	Star.mark!("empty receiver reserved capacity")
}

noop_concat_alias_chain! : List(U8) => {}
noop_concat_alias_chain! = |a| {
	base_vals = if (a.is_empty()) [1.U8, 2, 3] else a
	strs = base_vals.map(|byte| "noop-concat-${byte.to_str()}-padded-past-24")
	snap = base_vals.map(|byte| "noop-concat-${byte.to_str()}-padded-past-24")
	fresh_s = "noop-concat-mutated-longer-than-24-${a.len().to_str()}"
	keep = strs

	left_noop = strs.concat([])
	w1 = Star.start_measure!("noop concat []->set")
	left_mut = left_noop.set(0, fresh_s) ?? crash "left_noop set"
	s1 = w1.finish!()
	if OraclePolicy.lss_violated(s1.allocs + s1.reallocs != 0) {
		crash "shared.concat([]) did not produce a unique copy: ${Str.inspect(s1)}"
	}

	right_noop = [].concat(strs)
	w2 = Star.start_measure!("noop [] concat->set")
	right_mut = right_noop.set(0, fresh_s) ?? crash "right_noop set"
	s2 = w2.finish!()
	if OraclePolicy.lss_violated(s2.allocs + s2.reallocs != 0) {
		crash "[].concat(shared) did not produce a unique copy: ${Str.inspect(s2)}"
	}

	empty_shared = List.with_capacity(4)
	keep_empty = empty_shared
	empty_mut = empty_shared.concat([]).append(fresh_s)
	if empty_mut != [fresh_s] or !keep_empty.is_empty() or keep_empty.capacity() != 4 {
		crash "noop concat on empty shared capacity corrupted alias"
	}
	if keep != snap or left_mut.get(0) != Ok(fresh_s) or right_mut.get(0) != Ok(fresh_s) {
		crash "noop concat alias chain mutated retained alias or wrong result"
	}
	Star.mark!("noop concat alias chain")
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
}).with_goals(["shared", "growth", "overlap", "empty left", "empty right", "zst and str slice", "empty receiver reserved capacity", "noop concat alias chain", "mutant:reversed", "mutant:truncated", "mutant:wrong suffix", "mutant:quadratic copies"])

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
