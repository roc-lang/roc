app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import FoldHelper
import HoEffect
import ListHoProbe
import OraclePolicy

## List.fold, fold_with_index, fold_until, fold_with_index_until, fold_rev
## and for_each!.
##
## The reference folds the keys in an explicit loop. A positional hash state
## makes every step's order, index and count observable: a skipped, repeated
## or reordered step changes the result. fold_until and
## fold_with_index_until must stop at the first Break and return its state; a
## poisoned item after it crashes the step if it is ever called. for_each!
## marks one event per position, and trace rules registered inside the
## measured region require each exactly once, in order.
##
## None of them requests anything beyond the state the caller passes. A
## refcounted state (the longest item so far) checks that the initial state
## and every input item the step drops are released during the call, and the
## winner stays alive exactly once.
Input : { keys : List(U8), rule : U8 }

## Mode 0 never breaks, mode 1 breaks at once, others break on multiples.
stops : U8, U64 -> Bool
stops = |rule, key| {
	mode = (rule % 6).to_u64()
	if mode == 0 {
		False
	} else if mode == 1 {
		True
	} else {
		key % (mode + 2) == 0
	}
}

at : List(U8), U64 -> U8
at = |keys, i| keys.get(i) ?? crash "missing key ${i.to_str()}"

## A state with this bit set came out of a Break; mixed states never have it.
broken_bit : U64
broken_bit = 9223372036854775808

mix_raw : U64, U64 -> U64
mix_raw = |state, key| state.times_wrap(31).plus_wrap(key + 1) % broken_bit

broke_raw : U64, U64 -> U64
broke_raw = |state, key| state.times_wrap(13).plus_wrap(key + 1000) % broken_bit + broken_bit

## The step functions the measured folds use. A step that receives a state
## produced by Break means the fold kept calling its step after the Break.
mix : U64, U64 -> U64
mix = |state, key| if (state >= broken_bit) crash "a fold stepped past its Break" else mix_raw(state, key)

broke : U64, U64 -> U64
broke = |state, key| if (state >= broken_bit) crash "a fold stepped past its Break" else broke_raw(state, key)

Variant : [Fold, Indexed, Rev, Until, IndexedUntil]

## Each step's contribution: the key, mixed with its index where indexed.
term : Variant, U64, U64 -> U64
term = |variant, key, i| match variant {
	Indexed => key * 7 + i
	IndexedUntil => key * 7 + i
	_ => key
}

breaks : Variant -> Bool
breaks = |variant| match variant {
	Until => True
	IndexedUntil => True
	_ => False
}

## The reference fold over keys, in the order the variant walks them.
hash_ref : List(U8), (U8, U64 -> a), (a -> U64), U8, Variant -> U64
hash_ref = |keys, make, key, rule, variant| {
	n = keys.len()
	var $state = 17
	var $step = 0
	while $step < n {
		i = if (variant == Rev) n - 1 - $step else $step
		k = key(make(at(keys, i), i))
		t = term(variant, k, i)
		if breaks(variant) and stops(rule, k) {
			return broke($state, t)
		}
		$state = mix($state, t)
		$step = $step + 1
	}
	$state
}

first_break : List(U8), (U8, U64 -> a), (a -> U64), U8 -> U64
first_break = |keys, make, key, rule| {
	var $i = 0
	while $i < keys.len() {
		if stops(rule, key(make(at(keys, $i), $i))) {
			return $i
		}
		$i = $i + 1
	}
	keys.len()
}

hashes! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64), Str => {} where [a.is_eq : a, a -> Bool]
hashes! = |{ keys, rule }, shape, make, pad, key, heap, family| {
	check! = |variant, label, op| {
		_ = ListHoProbe.run!({ label: "${label} ${family}", keys, shape, make, pad, heap, op, expected: hash_ref(keys, make, key, rule, variant), storage: ListHoProbe.borrowed, owned: 0, limit: 0 })
		{}
	}
	check!(Fold, "fold", |xs| xs.fold(17, |s, x| mix(s, key(x))))
	check!(Indexed, "fold_with_index", |xs| xs.fold_with_index(17, |s, x, i| mix(s, key(x) * 7 + i)))
	check!(Rev, "fold_rev", |xs| xs.fold_rev(17, |x, s| mix(s, key(x))))
	check!(Until, "fold_until", |xs| xs.fold_until(17, |s, x| if (stops(rule, key(x))) Break(broke(s, key(x))) else Continue(mix(s, key(x)))))
	check!(
		IndexedUntil,
		"fold_with_index_until",
		|xs| xs.fold_with_index_until(17, |s, x, i| if (stops(rule, key(x))) Break(broke(s, key(x) * 7 + i)) else Continue(mix(s, key(x) * 7 + i))),
	)
	call = "for_each! ${family} call"
	n = keys.len()
	_ = HoEffect.run!({
		label: "for_each! ${family}",
		keys,
		shape,
		make,
		pad,
		heap,
		op!: |xs| xs.for_each!(|_| Star.mark!(call)),
		expected: {},
		storage: ListHoProbe.borrowed,
		owned: 0,
		limit: 0,
		rules: if (n == 0) [Forbidden(call)] else [Count(call, n)],
		hold: [call],
	})
	{}
}

## for_each! on positioned items: one event per position, in order.
traced! : Input, ListHoProbe.Shape => {}
traced! = |{ keys, .. }, shape| {
	names = HoEffect.labels("for_each!", keys.len())
	_ = HoEffect.run!({
		label: "for_each! positions",
		keys,
		shape,
		make: HoEffect.indexed,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op!: |xs| xs.for_each!(|x| Star.mark!(HoEffect.label(names, x))),
		expected: {},
		storage: ListHoProbe.borrowed,
		owned: 0,
		limit: 0,
		rules: HoEffect.visits(names, keys.len()),
		hold: names,
	})
	{}
}

## The state is the longest item so far, a later one in walk order winning
## ties; a Break makes the breaking item the final state.
Pick : [Initial, Item(U64)]

pick_ref : List(U8), (U8, U64 -> a), (a -> U64), U8, Variant, U64 -> Pick
pick_ref = |keys, make, key, rule, variant, initial_key| {
	n = keys.len()
	var $best = Initial
	var $best_key = initial_key
	var $step = 0
	while $step < n {
		i = if (variant == Rev) n - 1 - $step else $step
		k = key(make(at(keys, i), i))
		if breaks(variant) and stops(rule, k) {
			return Item(i)
		}
		if k >= $best_key {
			$best = Item(i)
			$best_key = k
		}
		$step = $step + 1
	}
	$best
}

picks! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64), (() -> a), U64, Str => {} where [a.is_eq : a, a -> Bool]
picks! = |{ keys, rule }, shape, make, pad, key, heap, initial, initial_allocs, family| {
	better = |state, x| if (key(x) >= key(state)) x else state
	check! = |variant, label, op| {
		chosen = pick_ref(keys, make, key, rule, variant, key(initial()))
		expected = match chosen {
			Initial => initial()
			Item(i) => make(at(keys, i), i)
		}
		owned = match chosen {
			Initial => heap(expected)
			Item(_) => if (ListHoProbe.retains(shape)) 0 else heap(expected)
		}
		_ = ListHoProbe.run!({ label: "${label} state ${family}", keys, shape, make, pad, heap, op, expected, storage: ListHoProbe.borrowed, owned, limit: initial_allocs })
		{}
	}
	check!(Fold, "fold", |xs| xs.fold(initial(), better))
	check!(Indexed, "fold_with_index", |xs| xs.fold_with_index(initial(), |s, x, _| better(s, x)))
	check!(Rev, "fold_rev", |xs| xs.fold_rev(initial(), |x, s| better(s, x)))
	check!(Until, "fold_until", |xs| xs.fold_until(initial(), |s, x| if (stops(rule, key(x))) Break(x) else Continue(better(s, x))))
	check!(IndexedUntil, "fold_with_index_until", |xs| xs.fold_with_index_until(initial(), |s, x, _| if (stops(rule, key(x))) Break(x) else Continue(better(s, x))))
	{}
}

poison_key : U64
poison_key = 1000000

## A poisoned item after the first Break crashes the step if it runs.
poisoned! : Input => {}
poisoned! = |{ keys, rule }| {
	b = first_break(keys, ListHoProbe.u64, |x| x, rule)
	if b < keys.len() {
		items = ListHoProbe.fresh(keys, ListHoProbe.u64).append(poison_key)
		guard = |x| if (x == poison_key) crash "a fold step ran after the first Break" else x
		until = items.fold_until(17, |s, x| if (stops(rule, guard(x))) Break(broke(s, x)) else Continue(mix(s, x)))
		indexed = items.fold_with_index_until(17, |s, x, i| if (stops(rule, guard(x))) Break(broke(s, x * 7 + i)) else Continue(mix(s, x * 7 + i)))
		if until != hash_ref(keys, ListHoProbe.u64, |x| x, rule, Until) or indexed != hash_ref(keys, ListHoProbe.u64, |x| x, rule, IndexedUntil) {
			crash "a poisoned fold returned the wrong state"
		}
		Star.mark!("stopped at Break")
	}
}

witnesses! : Input => {}
witnesses! = |{ keys, rule }| {
	n = keys.len()
	id = |x| x
	forward = hash_ref(keys, ListHoProbe.u64, id, rule, Fold)
	backward = hash_ref(keys, ListHoProbe.u64, id, rule, Rev)
	if n >= 2 and backward != forward {
		# Walking from the wrong end gives the reverse fold's state.
		if backward == hash_ref(keys, ListHoProbe.u64, id, rule, Fold) {
			crash "a reversed fold went undetected"
		}
		Star.mark!("mutant:reversed")
	}
	if n >= 1 {
		var $off = 17
		var $i = 0
		while $i < n {
			$off = mix($off, at(keys, $i).to_u64() * 7 + $i + 1)
			$i = $i + 1
		}
		if $off == hash_ref(keys, ListHoProbe.u64, id, rule, Indexed) {
			crash "an off-by-one index went undetected"
		}
		Star.mark!("mutant:index off by one")
		# The last step applied twice.
		if mix(forward, at(keys, n - 1).to_u64()) == forward {
			crash "a repeated step went undetected"
		}
		Star.mark!("mutant:repeated step")
		# An input item kept alive past the call is one allocation too many.
		texts = ListHoProbe.fresh(keys, ListHoProbe.text)
		if ListHoProbe.heap_sum(texts, ListHoProbe.heap_text) > 0 {
			base = Star.live_alloc_count!()
			strings = ListHoProbe.fresh(keys, ListHoProbe.text)
			total = Star.measure!("retained control", || strings.fold(0, |s, x| s + x.count_utf8_bytes()))
			if ListHoProbe.balance(base, Star.live_alloc_count!()) != Leaked or strings != texts or total.value == 0 {
				crash "an input kept alive past the call went undetected"
			}
			Star.mark!("mutant:retained input")
		}
	}
	b = first_break(keys, ListHoProbe.u64, id, rule)
	if b < n {
		until = hash_ref(keys, ListHoProbe.u64, id, rule, Until)
		# Returning the state before the Break instead of its payload.
		var $before = 17
		var $j = 0
		while $j < b {
			$before = mix($before, at(keys, $j).to_u64())
			$j = $j + 1
		}
		if $before == until {
			crash "dropping the Break payload went undetected"
		}
		Star.mark!("mutant:dropped Break state")
		if b + 1 < n {
			# Treating Break like Continue folds the rest as well.
			var $ignored = broke_raw($before, at(keys, b).to_u64())
			var $m = b + 1
			while $m < n {
				k = at(keys, $m).to_u64()
				$ignored = if (stops(rule, k)) broke_raw($ignored, k) else mix_raw($ignored, k)
				$m = $m + 1
			}
			if $ignored != until {
				Star.mark!("mutant:ignored Break")
			}
		}
	}
}

zst! : List(U8), U8, ListHoProbe.Shape => {}
zst! = |keys, rule, shape| {
	n = keys.len()
	break_early = rule % 2 == 0 and n > 0
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	res = Star.measure!(
		"zst fold",
		|| {
			f = input.fold(0.U64, |acc, {}| acc + 1)
			fr = input.fold_rev(0.U64, |{}, acc| acc + 1)
			fu = input.fold_until(0.U64, |acc, {}| if (break_early) Break(acc + 10) else Continue(acc + 1))
			fi = input.fold_with_index(0.U64, |acc, {}, i| acc + i + 1)
			fiu = input.fold_with_index_until(0.U64, |acc, {}, i| if (break_early) Break(acc + i + 10) else Continue(acc + i + 1))
			(f, fr, fu, fi, fiu)
		},
	)
	now = Star.live_alloc_count!()
	(f, fr, fu, fi, fiu) = res.value
	expected_sum = n * (n + 1) // 2
	expected_u = if (break_early) 10 else n
	expected_iu = if (break_early) 10 else expected_sum
	if f != n or fr != n or fu != expected_u or fi != expected_sum or fiu != expected_iu or keep != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST list fold wrong result"
	}
	if OraclePolicy.lss_violated(res.stats.allocs + res.stats.reallocs + res.stats.requested_bytes != 0) {
		crash "ZST list fold allocated: ${Str.inspect(res.stats)}"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list fold")
	call = "zst for_each"
	fe_rules = if (n == 0) [Forbidden(call)] else [Count(call, n)]
	fe_res = Star.measure!(
		"zst for_each",
		|| {
			Star.trace_rules!(fe_rules)
			input.for_each!(|{}| Star.mark!(call))
		},
	)
	now_fe = Star.live_alloc_count!()
	if OraclePolicy.lss_violated(fe_res.stats.allocs + fe_res.stats.reallocs + fe_res.stats.requested_bytes != 0) {
		crash "ZST list for_each allocated: ${Str.inspect(fe_res.stats)}"
	}
	ListHoProbe.live!(base, now_fe, 0, || "ZST list for_each")
}

## #13737: integer-backed nominal fold.
NomNum := U64.{
	to_u64 : NomNum -> U64
	to_u64 = |NomNum.(n)| n

	zero : NomNum
	zero = NomNum.(0)

	one : NomNum
	one = NomNum.(1)

	two : NomNum
	two = NomNum.(2)

	add : NomNum, NomNum -> NomNum
	add = |NomNum.(a), NomNum.(b)| NomNum.(a.plus_wrap(b))
}

## #13667: cross-module generic fold over record state + refcounted List(Str).
apply_fold : (s, a -> s), s, a -> s
apply_fold = |f, s, a| f(s, a)

extra_fold_checks! : List(U8) => {}
extra_fold_checks! = |keys| {
	salt = keys.len()
	# #13737
	const_sum = [NomNum.one, NomNum.two].fold(NomNum.zero, NomNum.add).to_u64()
	dyn_items = keys.map(|k| NomNum.(k.to_u64())).append(NomNum.(salt))
	dyn_sum = dyn_items.fold(NomNum.(0), NomNum.add).to_u64()
	var $expected_sum = salt
	for k in keys {
		$expected_sum = $expected_sum.plus_wrap(k.to_u64())
	}
	if const_sum != 3 or dyn_sum != $expected_sum {
		crash "nominal integer fold wrong result: ${const_sum.to_str()} / ${dyn_sum.to_str()}"
	}
	Star.mark!("nominal u64 fold")

	# #13667
	texts = ListHoProbe.fresh(keys, ListHoProbe.text)
	init = { out: List.with_capacity(keys.len()), n: 0 }
	w = Star.start_measure!("cross-module generic fold")
	folded = texts.fold(init, |state, item| apply_fold(FoldHelper.push, state, item))
	stats = w.finish!()
	var $expected_out = List.with_capacity(keys.len())
	for k in keys {
		$expected_out = $expected_out.append((ListHoProbe.text_len(k) % 256).to_u8_wrap())
	}
	if folded.out != $expected_out or folded.n != keys.len() {
		crash "cross-module generic fold wrong result"
	}
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 0) {
		crash "cross-module generic fold copied pre-reserved record List field: ${Str.inspect(stats)}"
	}
	Star.mark!("cross-module generic fold")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys, rule } = input
	if keys.len() > 40 {
		return Fuzz.reject
	}
	# The initial refcounted state's length depends on the input, so it is
	# built at run time on the heap rather than folded into a constant.
	initial_len = 24 + keys.len() % 7
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		hashes!(input, shape, ListHoProbe.u64, 0, |x| x, ListHoProbe.heap_none, "U64")
		hashes!(input, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text, "Str")
		hashes!(input, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts, "List(Str)")
		traced!(input, shape)
		ListHoProbe.settled!(base, || "folds on a ${ListHoProbe.name(shape)} list")
		picks!(input, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text, || Str.repeat("i", initial_len), 1, "Str")
		picks!(input, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts, || [Str.repeat("i", initial_len), "j"], 2, "List(Str)")
		zst!(keys, rule, shape)
		ListHoProbe.settled!(base, || "refcounted folds on a ${ListHoProbe.name(shape)} list")
	}
	poisoned!(input)
	ListHoProbe.settled!(base, || "poisoned folds")
	extra_fold_checks!(keys)
	ListHoProbe.settled!(base, || "nominal and cross-module folds")
	n = keys.len()
	b = first_break(keys, ListHoProbe.u64, |x| x, rule)
	if n == 0 {
		Star.mark!("empty")
	} else if n == 1 {
		Star.mark!("singleton")
	}
	if b == 0 and n > 0 {
		Star.mark!("first item breaks")
	} else if b + 1 == n {
		Star.mark!("last item breaks")
	} else if b < n {
		Star.mark!("interior break")
	} else if n > 0 {
		Star.mark!("no break")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8), U8 -> Fuzz.Example(Input)
example = |name, keys, rule| Fuzz.example({ name, revision: "1", make: || { keys, rule } })

property = Fuzz.target_with!({
	name: "listHoFold",
	generator: { keys: ListHoProbe.small, rule: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], 2),
		example("singleton", [5], 0),
		example("first item breaks", [4, 1, 2], 2),
		example("last item breaks", [1, 3, 5, 4], 2),
		example("interior break", [1, 3, 8, 5, 7, 9], 2),
		example("no break", ListHoProbe.ramp(40, 3), 0),
		example("ties", [5, 5, 9, 9, 5, 9], 0),
		example("inline and heap", [0, 1, 4, 5, 8, 255, 12, 13, 18], 3),
	],
}).with_goals([
	"empty",
	"singleton",
	"first item breaks",
	"last item breaks",
	"interior break",
	"no break",
	"stopped at Break",
	"nominal u64 fold",
	"cross-module generic fold",
	"mutant:reversed",
	"mutant:index off by one",
	"mutant:repeated step",
	"mutant:retained input",
	"mutant:dropped Break state",
	"mutant:ignored Break",
])

sample : U64 -> List(U64)
sample = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.workload({ name: "fold", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.fold(0, |s, x| mix(s, x)), max_growth: Linear }),
	Bench.workload({ name: "fold_rev", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.fold_rev(0, |x, s| mix(s, x)), max_growth: Linear }),
	Bench.workload({ name: "fold_with_index_until", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.fold_with_index_until(0, |s, x, i| Continue(mix(s, x + i))), max_growth: Linear }),
	Bench.workload({ name: "fold_until break at 0", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.fold_until(0, |s, _| Break(s)), max_growth: Constant }),
])
