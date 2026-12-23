app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import IntModel
import OraclePolicy

## Integer ranges for all ten integer types: `to`, `until`,
## `range_inclusive_to`, `range_exclusive_to`, `range_inclusive_from`,
## `range_exclusive_from`, and the hooks `range_len_if_known` and
## `range_iter` that `Range.step_by`, `Range.len_if_known`, `Range.iter` and
## `Range.iter_rev` call. The reference is the arithmetic progression
## `lower + k * step` bounded by `upper`: its exact length (unknown past
## U64.highest) and its last member come from IntModel, and members are
## stepped with exact addition, so no range may wrap past either end of the
## width. Up to 41 items of each iterator are compared, which covers the
## whole of every range of at most 40 items and the start of longer ones.
## Stepping through an integer range must allocate nothing.
Input : { a : IntModel.Pick, b : IntModel.Pick, near : Bool, span : I8, step : IntModel.Pick }

cap : U64
cap = 41

## The first `cap` items of an iterator, its reported length, and how many
## items a measured walk over the same iterator saw.
Seen(t) : { items : List(t), hint : Try(U64, [Unknown]) }

take : Iter(t), U64 -> List(t)
take = |iter, limit| {
	var $rest = iter
	var $items = []
	var $going = Bool.True
	while $going and $items.len() < limit {
		match Iter.next($rest) {
			One({ item, rest }) => {
				$items = $items.append(item)
				$rest = rest
			}
			Skip({ rest }) => {
				$rest = rest
			}
			Done => {
				$going = Bool.False
			}
		}
	}
	$items
}

## Walk without collecting, so the measurement covers only stepping.
walk : Iter(t), U64 -> U64
walk = |iter, limit| {
	var $rest = iter
	var $n = 0.U64
	var $going = Bool.True
	while $going and $n < limit {
		match Iter.next($rest) {
			One({ item: _, rest }) => {
				$n = $n + 1
				$rest = rest
			}
			Skip({ rest }) => {
				$rest = rest
			}
			Done => {
				$going = Bool.False
			}
		}
	}
	$n
}

## The reference: the first `cap` members in iteration order, and the length.
Expected(m) : { items : List(m), count : Try(U64, [Unknown]) }

expected : IntModel.Model(m), m, m, m, Bool, [To, From] -> Expected(m)
expected = |model, lower, upper, step, inclusive, direction|
	match (model.progression)(lower, upper, step, inclusive) {
		Err(Empty) => { items: [], count: Ok(0) }
		Ok(p) => {
			var $items = []
			var $current = match direction {
				To => lower
				From => p.last
			}
			var $going = Bool.True
			while $going and $items.len() < cap {
				$items = $items.append($current)
				next = match direction {
					To => (model.add)($current, step)
					From => (model.sub)($current, step)
				}
				beyond = match direction {
					To => (model.compare)(next.value, p.last) == Greater
					From => (model.compare)(next.value, lower) == Less
				}
				if !next.fits or beyond {
					$going = Bool.False
				} else {
					$current = next.value
				}
			}
			{ items: $items, count: p.count }
		}
	}

## The problems with one observed range.
judge : IntModel.Width(t, u, m), Expected(m), Seen(t), Try(U64, [Unknown]) -> List(Str)
	where [t.is_eq : t, t -> Bool]
judge = |w, want, seen, want_hint| {
	items = want.items.map(w.of)
	[
		("items", seen.items == items),
		("length", seen.hint == want_hint),
	].keep_if(|(_, ok)| !ok).map(|(label, _)| label)
}

witness! : List(Str), Str, Str => {}
witness! = |problems, clause, label| {
	if !problems.contains(clause) {
		crash "${label} was not detected by the ${clause} check"
	}
	Star.mark!(label)
}

check! : IntModel.Width(t, u, m), Input => {}
	where [
		t.is_eq : t, t -> Bool,
		t.to : t, t -> Iter(t),
		t.until : t, t -> Iter(t),
		t.range_inclusive_to : t, t -> Range(t),
		t.range_exclusive_to : t, t -> Range(t),
		t.range_inclusive_from : t, t -> Range(t),
		t.range_exclusive_from : t, t -> Range(t),
		t.range_len_if_known : t, t, t, [Exclusive, Inclusive] -> Try(U64, [Unknown]),
		t.range_iter : t, t, t, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(t),
	]
check! = |w, input| {
	model = w.model
	name = model.name
	of = w.of
	lower_m = (model.pick)(input.a)
	upper_m = if (input.near) (model.add)(lower_m, (model.of_i128)(input.span.to_i128())).value else (model.pick)(input.b)
	step_m = (model.pick)(input.step)
	one = model.one
	lower = of(lower_m)
	upper = of(upper_m)
	step = of(step_m)
	observe! = |label, iter| {
		walked = IntModel.none!(label, || walk(iter, cap))
		items = take(iter, cap)
		if walked != items.len() {
			crash "${name} ${label}: a second walk saw ${walked.to_str()} items, not ${items.len().to_str()}"
		}
		{ items, hint: Iter.len_if_known(iter) }
	}
	verify! = |label, want, seen, want_hint| {
		problems = judge(w, want, seen, want_hint)
		if !problems.is_empty() {
			crash "${name} ${label} from ${(model.show)(lower_m)} to ${(model.show)(upper_m)} step ${(model.show)(step_m)}: wrong ${Str.inspect(problems)}; got ${Str.inspect(seen)}, expected ${Str.inspect(want.items.map(of))} of ${Str.inspect(want.count)}"
		}
	}
	unit_inclusive = expected(model, lower_m, upper_m, one, Bool.True, To)
	unit_exclusive = expected(model, lower_m, upper_m, one, Bool.False, To)
	stepped = |inclusive, direction| expected(model, lower_m, upper_m, step_m, inclusive, direction)

	# Iter.len_if_known reports every length that fits a U64 exactly, as
	# Range.len_if_known does for the same bounds. I64's `to` and `until`
	# once took theirs from an I64 difference and lost lengths from 2^63 up.
	past_i64! = |label, count| match count {
		Ok(n) if model.signed and model.bits == 64 and n > I64.highest.to_u64_wrap() => Star.mark!("${name} ${label} length past I64.highest is exact")
		_ => {}
	}
	to = observe!("to", lower.to(upper))
	verify!("to", unit_inclusive, to, unit_inclusive.count)
	past_i64!("to", unit_inclusive.count)
	until = observe!("until", lower.until(upper))
	verify!("until", unit_exclusive, until, unit_exclusive.count)
	past_i64!("until", unit_exclusive.count)

	plain = lower.range_inclusive_to(upper)
	verify!("range_inclusive_to", unit_inclusive, observe!("range_inclusive_to", plain.iter()), unit_inclusive.count)
	if plain.len_if_known() != unit_inclusive.count {
		crash "${name} range_inclusive_to length ${Str.inspect(plain.len_if_known())}"
	}
	plain_exclusive = lower.range_exclusive_to(upper)
	verify!("range_exclusive_to", unit_exclusive, observe!("range_exclusive_to", plain_exclusive.iter()), unit_exclusive.count)

	for (inclusive, direction, label) in [(Bool.True, To, "inclusive to"), (Bool.False, To, "exclusive to"), (Bool.True, From, "inclusive from"), (Bool.False, From, "exclusive from")] {
		range = match direction {
			To => if (inclusive) lower.range_inclusive_to(upper) else lower.range_exclusive_to(upper)
			From => if (inclusive) upper.range_inclusive_from(lower) else upper.range_exclusive_from(lower)
		}
		unit = expected(model, lower_m, upper_m, one, inclusive, direction)
		verify!(label, unit, observe!(label, range.iter()), unit.count)
		if range.len_if_known() != unit.count {
			crash "${name} ${label} length ${Str.inspect(range.len_if_known())}, expected ${Str.inspect(unit.count)}"
		}
		want = stepped(inclusive, direction)
		with_step = range.step_by(step)
		seen = observe!("${label} step_by", with_step.iter())
		verify!("${label} step_by", want, seen, want.count)
		if with_step.len_if_known() != want.count {
			crash "${name} ${label} step_by length ${Str.inspect(with_step.len_if_known())}, expected ${Str.inspect(want.count)}"
		}
		# Reversal walks the same members the other way.
		reversed = stepped(inclusive, if (direction == To) From else To)
		verify!("${label} iter_rev", reversed, observe!("${label} iter_rev", with_step.iter_rev()), reversed.count)
		bound = if (inclusive) Inclusive else Exclusive
		hint = IntModel.none!("range_len_if_known", || lower.range_len_if_known(upper, step, bound))
		if hint != want.count {
			crash "${name} range_len_if_known ${label}: ${Str.inspect(hint)}, expected ${Str.inspect(want.count)}"
		}
		# range_iter carries the length it is handed, which must be exact or
		# unknown (an `Ok` count is a promise the iterator may not outlive).
		verify!("range_iter ${label}", want, observe!("range_iter", lower.range_iter(upper, step, bound, direction, Err(Unknown))), Err(Unknown))
		verify!("range_iter exact ${label}", want, observe!("range_iter exact", lower.range_iter(upper, step, bound, direction, want.count)), want.count)

		if direction == To and inclusive and (model.same)(upper_m, model.highest) and !want.items.is_empty() and want.count != Err(Unknown) and want.count != Ok(cap) {
			match want.count {
				Ok(n) if n < cap => {
					Star.mark!("${name} stepped range reaches highest")
					witness!(judge(w, want, { ..seen, items: seen.items.append(of(model.lowest)) }, want.count), "items", "mutant:range wraps past highest")
				}
				_ => {}
			}
		}
		if direction == From and !want.items.is_empty() and !(model.same)(upper_m, want.items.first() ?? upper_m) {
			Star.mark!("${name} descending range aligned to lower")
			witness!(judge(w, want, { ..seen, items: seen.items.prepend(upper) }, want.count), "items", "mutant:descending range starts at upper")
		}
		if (model.sign)(step_m) == Zero {
			Star.mark!("${name} zero step")
			if (model.compare)(lower_m, upper_m) == Less {
				witness!(judge(w, want, { ..seen, items: [lower, lower] }, want.count), "items", "mutant:zero step repeats")
			}
		}
		if model.signed and (model.sign)(step_m) == Negative {
			Star.mark!("${name} negative step")
		}
	}

	match unit_inclusive.count {
		Err(Unknown) => {
			Star.mark!("${name} length unknown")
			witness!(judge(w, unit_inclusive, { ..to, hint: Ok(0) }, unit_inclusive.count), "length", "mutant:unknown length wraps")
		}
		Ok(0) => {
			Star.mark!("${name} empty range")
		}
		Ok(1) => {
			Star.mark!("${name} single item")
			witness!(judge(w, unit_exclusive, { ..until, items: to.items }, unit_exclusive.count), "items", "mutant:exclusive range includes the end")
		}
		Ok(n) => {
			# n is at least 2 here and may be U64.highest, so the off-by-one
			# length is one short rather than one long.
			witness!(judge(w, unit_inclusive, { ..to, hint: Ok(n - 1) }, unit_inclusive.count), "length", "mutant:length off by one")
			if n < cap {
				witness!(judge(w, unit_inclusive, { ..to, items: to.items.drop_last(1) }, unit_inclusive.count), "items", "mutant:inclusive range drops the end")
				if (model.same)(upper_m, model.highest) {
					Star.mark!("${name} range ends at highest")
					witness!(judge(w, unit_inclusive, { ..to, items: to.items.append(of(model.lowest)) }, unit_inclusive.count), "items", "mutant:to wraps past highest")
				}
			}
		}
	}
}

## Direct `for`-loop stepping over `0..<n` with `Star.start_measure!` / `finish!`
## avoids both the measurement closure and `.boxy` heap step closures via
## loop step slots (`design.md` "Loop Step Slots").
for_loop_direct! : U64 => {}
for_loop_direct! = |n| {
	bounded = U64.min(n, cap)
	var $sum = 0.U64
	window = Star.start_measure!("for 0..<n")
	for i in 0.U64..<bounded {
		$sum = $sum.plus_wrap(i)
	}
	stats = window.finish!()
	expected_sum = if (bounded == 0) 0 else bounded * (bounded - 1) // 2
	if $sum != expected_sum {
		crash "direct for 0..<n sum ${$sum.to_str()} != ${expected_sum.to_str()}"
	}
	if stats.exit_live_allocs != stats.entry_live_allocs {
		crash "direct for 0..<n changed live allocations: ${Str.inspect(stats)}"
	}
	if !OraclePolicy.boxy_closures and (stats.allocs + stats.reallocs + stats.deallocs != 0 or stats.requested_bytes != 0) {
		crash "direct for 0..<n allocated: ${Str.inspect(stats)}"
	}
	Star.mark!("direct for 0..<n zero-alloc")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	for_loop_direct!(if (input.near) input.span.to_u64_wrap() else input.a.lo % (cap + 1))
	check!(IntModel.u8, input)
	check!(IntModel.i8, input)
	check!(IntModel.u16, input)
	check!(IntModel.i16, input)
	check!(IntModel.u32, input)
	check!(IntModel.i32, input)
	check!(IntModel.u64, input)
	check!(IntModel.i64, input)
	check!(IntModel.u128, input)
	check!(IntModel.i128, input)
	Fuzz.keep
}

## Steps are mostly small and positive; sometimes any operand.
step_generator : Fuzz.Generator(IntModel.Pick)
step_generator = Fuzz.map2(
	Fuzz.u8_in(0, 3),
	IntModel.pick,
	|mode, p| if (mode == 0) p else IntModel.small_pick((p.lo % 6).to_i64_wrap()),
)

example : Str, IntModel.Pick, I8, IntModel.Pick -> Fuzz.Example(Input)
example = |name, a, span, s| Fuzz.example({ name, revision: "1", make: || { a, b: IntModel.zero_pick, near: Bool.True, span, step: s } })

apart : Str, IntModel.Pick, IntModel.Pick, IntModel.Pick -> Fuzz.Example(Input)
apart = |name, a, b, s| Fuzz.example({ name, revision: "1", make: || { a, b, near: Bool.False, span: 0, step: s } })

small : I64 -> IntModel.Pick
small = IntModel.small_pick

goals : List(Str)
goals =
	IntModel.names.join_map(|n| ["${n} stepped range reaches highest", "${n} descending range aligned to lower", "${n} zero step", "${n} empty range", "${n} single item", "${n} range ends at highest"])
		.concat(["U64", "I64", "U128", "I128"].map(|n| "${n} length unknown"))
		.concat(["I64 to length past I64.highest is exact", "I64 until length past I64.highest is exact"])
		.concat(IntModel.signed_names.map(|n| "${n} negative step"))
		.concat([
			"direct for 0..<n zero-alloc",
			"mutant:range wraps past highest",
			"mutant:descending range starts at upper",
			"mutant:zero step repeats",
			"mutant:unknown length wraps",
			"mutant:exclusive range includes the end",
			"mutant:length off by one",
			"mutant:inclusive range drops the end",
			"mutant:to wraps past highest",
		])

property = Fuzz.target_with!({
	examples: [
		example("up to highest", IntModel.below_highest_pick, 1, small(1)),
		example("stepped to highest", IntModel.power_pick(127, 0), 0, small(1)),
		apart("stepped near highest", IntModel.below_highest_pick, IntModel.highest_pick, small(2)),
		apart("three below highest by two", { kind: 6, bit: 0, hi: 0, lo: 0 }, IntModel.highest_pick, small(2)),
		example("descending by three", small(0), 10, small(3)),
		example("single", small(5), 0, small(1)),
		example("empty", small(5), -1, small(1)),
		example("zero step", small(-2), 6, IntModel.zero_pick),
		example("negative step", small(-2), 6, small(-1)),
		example("around zero", small(-3), 6, small(2)),
		apart("whole width", IntModel.lowest_pick, IntModel.highest_pick, IntModel.one_pick),
		apart("whole width but the highest", IntModel.lowest_pick, IntModel.below_highest_pick, IntModel.one_pick),
		apart("whole width by highest", IntModel.lowest_pick, IntModel.highest_pick, IntModel.highest_pick),
		example("up from lowest", IntModel.lowest_pick, 4, small(1)),
		apart("random", IntModel.raw_pick(0x9e3779b97f4a7c15, 0xbf58476d1ce4e5b9), IntModel.raw_pick(0x94d049bb133111eb, 0x2545f4914f6cdd1d), IntModel.masked_pick(40, 7, 7)),
	],
	name: "intRange",
	generator: { a: IntModel.pick, b: IntModel.pick, near: Fuzz.map(Fuzz.u8_in(0, 2), |n| n != 0), span: Fuzz.i8_in(-3, 45), step: step_generator }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(goals)

target = Star.suite([
	property,
	# Stepping is constant work per item, so a walk is linear in its length.
	Bench.workload({ name: "I128 stepped from", cases: [1024.U64, 2048, 4096, 8192, 16384, 32768], setup: |n| n.to_i128(), run: |n| walk(I128.range_inclusive_from(3 * n, 0).step_by(3).iter(), U64.highest), max_growth: Linear }),
])
