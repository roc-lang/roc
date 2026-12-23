app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import HoEffect
import ListHoProbe
import OraclePolicy

## List.map_try, map_try!, keep_if_try, keep_if_try!, fold_try and fold_try!.
##
## The reference walks the keys in an explicit loop and stops at the first
## item whose callback returns Err. All six must return that first Err and
## never call the callback on a later item: a poisoned item after it crashes
## a pure callback, and for the effectful variants trace rules registered
## inside the measured region require exactly one event per visited
## position, in order, and none for the rest.
##
## map_try requests at most one buffer beyond what the transform allocates.
## keep_if_try works in place on an owned input, returns a shared input whose
## items are all kept as it is, and otherwise requests at most one buffer.
## fold_try requests nothing beyond the initial state. On Err the partial
## result and the consumed input must already be released right after the
## call.
Input : { keys : List(U8), rule : U8, fail : U8 }

## Mode 0 never fails, mode 1 fails at once, others fail on multiples.
fails : U8, U64 -> Bool
fails = |fail, key| {
	mode = (fail % 5).to_u64()
	if mode == 0 {
		False
	} else if mode == 1 {
		True
	} else {
		key % (mode + 3) == 0
	}
}

keeps : U8, U64 -> Bool
keeps = |rule, key| {
	mode = (rule % 8).to_u64()
	if mode == 0 {
		False
	} else if mode == 1 {
		True
	} else {
		key % mode == 0
	}
}

at : List(U8), U64 -> U8
at = |keys, i| keys.get(i) ?? crash "missing key ${i.to_str()}"

## Index of the first item whose key fails, or the length.
first_fail : List(U8), (U8, U64 -> a), (a -> U64), U8 -> U64
first_fail = |keys, make, key, fail| {
	var $i = 0
	while $i < keys.len() {
		if fails(fail, key(make(at(keys, $i), $i))) {
			return $i
		}
		$i = $i + 1
	}
	keys.len()
}

## The items 0 up to `end`, transformed in order.
table : List(U8), U64, (U8, U64 -> b) -> List(b)
table = |keys, end, item| {
	var $out = []
	var $i = 0
	while $i < end and $i < keys.len() {
		$out = $out.append(item(at(keys, $i), $i))
		$i = $i + 1
	}
	$out
}

## Items whose key is kept, in order.
kept_items : List(U8), (U8, U64 -> a), (a -> U64), U8 -> List(a)
kept_items = |keys, make, key, rule| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		item = make(at(keys, $i), $i)
		if keeps(rule, key(item)) {
			$out = $out.append(item)
		}
		$i = $i + 1
	}
	$out
}

try_storage : Try(List(b), e) -> U64
try_storage = |result| match result {
	Ok(list) => ListHoProbe.own(list)
	Err(_) => 0
}

calls_rule : Str, U64 -> List(Star.TraceRule)
calls_rule = |name, visited| if (visited == 0) [Forbidden(name)] else [Count(name, visited)]

grow : Str -> Str
grow = |s| Str.repeat("m", s.count_utf8_bytes() + 5)

## Positional hash: a reordered, repeated or skipped step changes it.
mix : U64, U64 -> U64
mix = |state, key| state.times_wrap(31).plus_wrap(key + 1)

map_try_shape! : Input, ListHoProbe.Shape => {}
map_try_shape! = |{ keys, fail, .. }, shape| {
	n = keys.len()
	retained = ListHoProbe.retains(shape)
	buffer = if (n == 0) 0 else 1
	f = first_fail(keys, ListHoProbe.u64, |x| x, fail)
	failed = f < n
	numbers = |x| if (fails(fail, x)) Err(x) else Ok(x * 3 + 1)
	_ = ListHoProbe.run!({
		label: "map_try U64",
		keys,
		shape,
		make: ListHoProbe.u64,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op: |xs| xs.map_try(numbers),
		expected: if (failed) Err(at(keys, f).to_u64()) else Ok(table(keys, n, |k, _| k.to_u64() * 3 + 1)),
		storage: try_storage,
		owned: 0,
		limit: buffer,
	})

	ft = first_fail(keys, ListHoProbe.text, ListHoProbe.key_text, fail)
	grown = table(keys, n, |k, i| grow(ListHoProbe.text(k, i)))
	made = ListHoProbe.heap_sum(table(keys, ft, |k, i| grow(ListHoProbe.text(k, i))), ListHoProbe.heap_text)
	strings = |s| if (fails(fail, s.count_utf8_bytes())) Err(s.count_utf8_bytes()) else Ok(grow(s))
	_ = ListHoProbe.run!({
		label: "map_try Str",
		keys,
		shape,
		make: ListHoProbe.text,
		pad: "",
		heap: ListHoProbe.heap_text,
		op: |xs| xs.map_try(strings),
		expected: if (ft < n) Err(ListHoProbe.text_len(at(keys, ft))) else Ok(grown),
		storage: try_storage,
		owned: if (ft < n) 0 else ListHoProbe.heap_sum(grown, ListHoProbe.heap_text),
		limit: buffer + made,
	})

	fl = first_fail(keys, ListHoProbe.texts, ListHoProbe.key_texts, fail)
	seconds = table(keys, n, |k, i| ListHoProbe.text(k // 2 + 1, i))
	lists = |l| if (fails(fail, ListHoProbe.key_texts(l))) Err(ListHoProbe.key_texts(l)) else Ok(l.get(1) ?? "")
	_ = ListHoProbe.run!({
		label: "map_try List(Str)",
		keys,
		shape,
		make: ListHoProbe.texts,
		pad: [],
		heap: ListHoProbe.heap_texts,
		op: |xs| xs.map_try(lists),
		expected: if (fl < n) Err(ListHoProbe.key_texts(ListHoProbe.texts(at(keys, fl), fl))) else Ok(seconds),
		storage: try_storage,
		owned: if (fl < n or retained) 0 else ListHoProbe.heap_sum(seconds, ListHoProbe.heap_text),
		limit: buffer,
	})

	# The effectful transform marks one event per position it sees.
	names = HoEffect.labels("map_try!", n)
	numbers! = |x| {
		Star.mark!(HoEffect.label(names, x))
		if fails(fail, HoEffect.key(x)) {
			Err(HoEffect.key(x))
		} else {
			Ok(x * 3 + 1)
		}
	}
	_ = HoEffect.run!({
		label: "map_try! U64",
		keys,
		shape,
		make: HoEffect.indexed,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op!: |xs| xs.map_try!(numbers!),
		expected: if (failed) Err(at(keys, f).to_u64()) else Ok(table(keys, n, |k, i| HoEffect.indexed(k, i) * 3 + 1)),
		storage: try_storage,
		owned: 0,
		limit: buffer,
		rules: if (n <= 16) HoEffect.visits(names, if (failed) f + 1 else n) else [],
		hold: names,
	})
	strings! = |s| {
		Star.mark!("map_try! Str call")
		strings(s)
	}
	_ = HoEffect.run!({
		label: "map_try! Str",
		keys,
		shape,
		make: ListHoProbe.text,
		pad: "",
		heap: ListHoProbe.heap_text,
		op!: |xs| xs.map_try!(strings!),
		expected: if (ft < n) Err(ListHoProbe.text_len(at(keys, ft))) else Ok(grown),
		storage: try_storage,
		owned: if (ft < n) 0 else ListHoProbe.heap_sum(grown, ListHoProbe.heap_text),
		limit: buffer + made,
		rules: calls_rule("map_try! Str call", if (ft < n) ft + 1 else n),
		hold: [],
	})
	lists! = |l| {
		Star.mark!("map_try! List(Str) call")
		lists(l)
	}
	_ = HoEffect.run!({
		label: "map_try! List(Str)",
		keys,
		shape,
		make: ListHoProbe.texts,
		pad: [],
		heap: ListHoProbe.heap_texts,
		op!: |xs| xs.map_try!(lists!),
		expected: if (fl < n) Err(ListHoProbe.key_texts(ListHoProbe.texts(at(keys, fl), fl))) else Ok(seconds),
		storage: try_storage,
		owned: if (fl < n or retained) 0 else ListHoProbe.heap_sum(seconds, ListHoProbe.heap_text),
		limit: buffer,
		rules: calls_rule("map_try! List(Str) call", if (fl < n) fl + 1 else n),
		hold: [],
	})
	if ListHoProbe.owned(shape) and failed and f > 0 {
		Star.mark!("failed after progress")
	}
}

## keep_if_try and keep_if_try! for one family.
keep_try! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64), Str => {} where [a.is_eq : a, a -> Bool]
keep_try! = |{ keys, rule, fail }, shape, make, pad, key, heap, family| {
	n = keys.len()
	retained = ListHoProbe.retains(shape)
	f = first_fail(keys, make, key, fail)
	failed = f < n
	kept = kept_items(keys, make, key, rule)
	all_kept = !failed and kept.len() == n
	expected = if (failed) Err(key(make(at(keys, f), f))) else Ok(kept)
	storage = |result| match result {
		Ok(list) => if (retained and all_kept) 0 else ListHoProbe.own(list)
		Err(_) => 0
	}
	pad_heap = if (shape == Slice and n > 0) heap(make(253, n + 1)) + heap(make(255, n + 2)) else 0
	owned = if (failed or retained) 0 else ListHoProbe.heap_sum(kept, heap) + (if (all_kept) pad_heap else 0)
	limit = if (ListHoProbe.owned(shape) or all_kept) 0 else 1
	predicate = |x| if (fails(fail, key(x))) Err(key(x)) else Ok(keeps(rule, key(x)))
	stats = ListHoProbe.run!({ label: "keep_if_try ${family}", keys, shape, make, pad, heap, op: |xs| xs.keep_if_try(predicate), expected, storage, owned, limit })
	if ListHoProbe.owned(shape) and !failed and !kept.is_empty() and kept.len() < n and stats.allocs == 0 {
		Star.mark!("in place")
	}
	if retained and all_kept and n > 0 {
		Star.mark!("shared all kept")
	}
	call = "keep_if_try! ${family} call"
	predicate! = |x| {
		Star.mark!(call)
		predicate(x)
	}
	_ = HoEffect.run!({ label: "keep_if_try! ${family}", keys, shape, make, pad, heap, op!: |xs| xs.keep_if_try!(predicate!), expected, storage, owned, limit, rules: calls_rule(call, if (failed) f + 1 else n), hold: [call] })
	{}
}

## keep_if_try! on positioned items: one event per visited position.
keep_traced! : Input, ListHoProbe.Shape => {}
keep_traced! = |{ keys, rule, fail }, shape| {
	n = keys.len()
	f = first_fail(keys, HoEffect.indexed, HoEffect.key, fail)
	failed = f < n
	kept = kept_items(keys, HoEffect.indexed, HoEffect.key, rule)
	all_kept = !failed and kept.len() == n
	names = HoEffect.labels("keep_if_try!", n)
	predicate! = |x| {
		Star.mark!(HoEffect.label(names, x))
		if fails(fail, HoEffect.key(x)) {
			Err(HoEffect.key(x))
		} else {
			Ok(keeps(rule, HoEffect.key(x)))
		}
	}
	retained = ListHoProbe.retains(shape)
	_ = HoEffect.run!({
		label: "keep_if_try! positions",
		keys,
		shape,
		make: HoEffect.indexed,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op!: |xs| xs.keep_if_try!(predicate!),
		expected: if (failed) Err(at(keys, f).to_u64()) else Ok(kept),
		storage: |result| match result {
			Ok(list) => if (retained and all_kept) 0 else ListHoProbe.own(list)
			Err(_) => 0
		},
		owned: 0,
		limit: if (ListHoProbe.owned(shape) or all_kept) 0 else 1,
		rules: if (n <= 16) HoEffect.visits(names, if (failed) f + 1 else n) else [],
		hold: names,
	})
	{}
}

## The reference fold_try with a positional hash state, which reveals order.
fold_hash : List(U8), (U8, U64 -> a), (a -> U64), U8 -> Try(U64, U64)
fold_hash = |keys, make, key, fail| {
	var $state = 17
	var $i = 0
	while $i < keys.len() {
		k = key(make(at(keys, $i), $i))
		if fails(fail, k) {
			return Err($state.times_wrap(7).plus_wrap(k))
		}
		$state = mix($state, k)
		$i = $i + 1
	}
	Ok($state)
}

hash_step : U8, (a -> U64) -> (U64, a -> Try(U64, U64))
hash_step = |fail, key| |state, x| if (fails(fail, key(x))) Err(state.times_wrap(7).plus_wrap(key(x))) else Ok(mix(state, key(x)))

fold_hash! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64), Str => {} where [a.is_eq : a, a -> Bool]
fold_hash! = |{ keys, fail, .. }, shape, make, pad, key, heap, family| {
	n = keys.len()
	f = first_fail(keys, make, key, fail)
	step = hash_step(fail, key)
	expected = fold_hash(keys, make, key, fail)
	_ = ListHoProbe.run!({ label: "fold_try ${family}", keys, shape, make, pad, heap, op: |xs| xs.fold_try(17, step), expected, storage: ListHoProbe.borrowed, owned: 0, limit: 0 })
	call = "fold_try! ${family} call"
	step! = |state, x| {
		Star.mark!(call)
		step(state, x)
	}
	_ = HoEffect.run!({ label: "fold_try! ${family}", keys, shape, make, pad, heap, op!: |xs| xs.fold_try!(17, step!), expected, storage: ListHoProbe.borrowed, owned: 0, limit: 0, rules: calls_rule(call, if (f < n) f + 1 else n), hold: [call] })
	{}
}

fold_traced! : Input, ListHoProbe.Shape => {}
fold_traced! = |{ keys, fail, .. }, shape| {
	n = keys.len()
	f = first_fail(keys, HoEffect.indexed, HoEffect.key, fail)
	names = HoEffect.labels("fold_try!", n)
	step = hash_step(fail, HoEffect.key)
	step! = |state, x| {
		Star.mark!(HoEffect.label(names, x))
		step(state, x)
	}
	_ = HoEffect.run!({
		label: "fold_try! positions",
		keys,
		shape,
		make: HoEffect.indexed,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op!: |xs| xs.fold_try!(17, step!),
		expected: fold_hash(keys, HoEffect.indexed, HoEffect.key, fail),
		storage: ListHoProbe.borrowed,
		owned: 0,
		limit: 0,
		rules: if (n <= 16) HoEffect.visits(names, if (f < n) f + 1 else n) else [],
		hold: names,
	})
	{}
}

## A refcounted state: the longest item so far, a later one winning ties.
## The state is either the initial value, made inside the measured call, or
## an input item, so ownership of both is observable.
Pick : [Initial, Item(U64)]

pick : List(U8), (U8, U64 -> a), (a -> U64), U8, U64 -> { at : Pick, failed : Bool }
pick = |keys, make, key, fail, initial_key| {
	var $best = Initial
	var $best_key = initial_key
	var $i = 0
	while $i < keys.len() {
		k = key(make(at(keys, $i), $i))
		if fails(fail, k) {
			return { at: $best, failed: True }
		}
		if k >= $best_key {
			$best = Item($i)
			$best_key = k
		}
		$i = $i + 1
	}
	{ at: $best, failed: False }
}

fold_pick! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64), (() -> a), U64 => {} where [a.is_eq : a, a -> Bool]
fold_pick! = |{ keys, fail, .. }, shape, make, pad, key, heap, initial, initial_allocs| {
	chosen = pick(keys, make, key, fail, key(initial()))
	value = match chosen.at {
		Initial => initial()
		Item(i) => make(at(keys, i), i)
	}
	owned = match chosen.at {
		Initial => heap(value)
		Item(_) => if (ListHoProbe.retains(shape)) 0 else heap(value)
	}
	step = |state, x| if (fails(fail, key(x))) Err(state) else Ok(if (key(x) >= key(state)) x else state)
	_ = ListHoProbe.run!({
		label: "fold_try state",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.fold_try(initial(), step),
		expected: if (chosen.failed) Err(value) else Ok(value),
		storage: ListHoProbe.borrowed,
		owned,
		limit: initial_allocs,
	})
	{}
}

poison_key : U64
poison_key = 1000000

## A poisoned item after the first failure crashes any later callback.
poisoned! : Input => {}
poisoned! = |{ keys, rule, fail }| {
	n = keys.len()
	f = first_fail(keys, ListHoProbe.u64, |x| x, fail)
	if f < n {
		items = ListHoProbe.fresh(keys, ListHoProbe.u64).append(poison_key)
		guard = |x| if (x == poison_key) crash "a try callback ran after the first Err" else x
		err = at(keys, f).to_u64()
		mapped = items.map_try(|x| if (fails(fail, guard(x))) Err(x) else Ok(x))
		filtered = items.keep_if_try(|x| if (fails(fail, guard(x))) Err(x) else Ok(keeps(rule, x)))
		folded = items.fold_try(17, |state, x| if (fails(fail, guard(x))) Err(state.times_wrap(7).plus_wrap(x)) else Ok(mix(state, x)))
		if mapped != Err(err) or filtered != Err(err) or folded != fold_hash(keys, ListHoProbe.u64, |x| x, fail) {
			crash "a poisoned try returned the wrong Err"
		}
		Star.mark!("stopped at Err")
	}
}

witnesses! : Input => {}
witnesses! = |{ keys, rule, fail }| {
	n = keys.len()
	f = first_fail(keys, ListHoProbe.u64, |x| x, fail)
	if f < n {
		expected = Err(at(keys, f).to_u64())
		# Skipping a failing item instead of stopping returns Ok.
		var $skipped = []
		var $i = 0
		while $i < n {
			k = at(keys, $i).to_u64()
			if !fails(fail, k) {
				$skipped = $skipped.append(k * 3 + 1)
			}
			$i = $i + 1
		}
		if Ok($skipped) == expected {
			crash "skipping a failing item went undetected"
		}
		Star.mark!("mutant:skipped Err")
		# The last failure instead of the first.
		var $last = f
		var $j = f
		while $j < n {
			if fails(fail, at(keys, $j).to_u64()) {
				$last = $j
			}
			$j = $j + 1
		}
		if at(keys, $last) != at(keys, f) {
			if Err(at(keys, $last).to_u64()) == expected {
				crash "returning the last Err went undetected"
			}
			Star.mark!("mutant:last Err")
		}
		# The state before the failing step instead of the step's Err.
		before = match fold_hash(table(keys, f, |k, _| k), ListHoProbe.u64, |x| x, fail) {
			Ok(s) => s
			Err(_) => crash "no failure before the first"
		}
		if Err(before) == fold_hash(keys, ListHoProbe.u64, |x| x, fail) {
			crash "returning the state before the failing step went undetected"
		}
		Star.mark!("mutant:state before failure")

		# An input item kept alive past a failed call is one allocation too many.
		f_text = first_fail(keys, ListHoProbe.text, ListHoProbe.key_text, fail)
		if f_text < n {
			texts = ListHoProbe.fresh(keys, ListHoProbe.text)
			if ListHoProbe.heap_sum(texts, ListHoProbe.heap_text) > 0 {
				base = Star.live_alloc_count!()
				strings = ListHoProbe.fresh(keys, ListHoProbe.text)
				failed = Star.measure!("retained control", || strings.map_try(|s| if (fails(fail, ListHoProbe.key_text(s))) Err({}) else Ok(s)))
				if ListHoProbe.balance(base, Star.live_alloc_count!()) != Leaked or strings != texts or failed.value != Err({}) {
					crash "an input kept alive past a failed call went undetected"
				}
				Star.mark!("mutant:retained input")
			}
		}
	}
	kept = kept_items(keys, ListHoProbe.u64, |x| x, rule)
	if f == n and !kept.is_empty() and kept.len() < n {
		# Copying an owned input exceeds the in-place ceiling of zero.
		owned = ListHoProbe.fresh(keys, ListHoProbe.u64)
		copy = Star.measure!("copy control", || kept_items(keys, |_, i| owned.get(i) ?? 0, |x| x, rule))
		if copy.value != kept or copy.stats.allocs + copy.stats.reallocs == 0 {
			crash "copying an owned input went undetected"
		}
		Star.mark!("mutant:copied owned input")
	}
}

zst! : List(U8), U8, U8, ListHoProbe.Shape => {}
zst! = |keys, rule, fail, shape| {
	n = keys.len()
	keep = rule % 2 == 0
	will_fail = fail % 3 == 0 and n > 0
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	alias = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	res = Star.measure!(
		"zst try",
		|| {
			mt = input.map_try(|{}| if (will_fail) Err(99.U64) else Ok({}))
			kt = input.keep_if_try(|{}| if (will_fail) Err(99.U64) else Ok(keep))
			ft = input.fold_try(0.U64, |acc, {}| if (will_fail) Err(99.U64) else Ok(acc + 1))
			mt_eff = input.map_try!(|{}| if (will_fail) Err(99.U64) else Ok({}))
			kt_eff = input.keep_if_try!(|{}| if (will_fail) Err(99.U64) else Ok(keep))
			ft_eff = input.fold_try!(0.U64, |acc, {}| if (will_fail) Err(99.U64) else Ok(acc + 1))
			(mt, kt, ft, mt_eff, kt_eff, ft_eff)
		},
	)
	now = Star.live_alloc_count!()
	(mt, kt, ft, mt_eff, kt_eff, ft_eff) = res.value
	expected_m = if (will_fail) Err(99.U64) else Ok(List.repeat({}, n))
	expected_k = if (will_fail) Err(99.U64) else Ok(if (keep) List.repeat({}, n) else [])
	expected_f = if (will_fail) Err(99.U64) else Ok(n)
	if mt != expected_m or kt != expected_k or ft != expected_f or mt_eff != expected_m or kt_eff != expected_k or ft_eff != expected_f or alias != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST list try wrong result"
	}
	if OraclePolicy.lss_violated(res.stats.allocs + res.stats.reallocs + res.stats.requested_bytes != 0) {
		crash "ZST list try allocated: ${Str.inspect(res.stats)}"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list try")
}

## #13665: unannotated `?` helper returning multiple error tags.
unannotated_multi_try = |xs| {
	if xs.is_empty() {
		Err(EmptyInput("a"))
	} else {
		Ok(xs.map_try(|x| if (x > 100) Err(TooLarge(x)) else Ok(x + 1))?)
	}
}

multi_tag_try! : List(U8) => {}
multi_tag_try! = |keys| {
	empty_u64 : List(U64)
	empty_u64 = if (keys.len() == 999999) [1] else []
	if unannotated_multi_try(empty_u64) != Err(EmptyInput("a")) {
		crash "unannotated multi-tag try failed on empty"
	}
	vals = keys.map(|k| k.to_u64())
	got = unannotated_multi_try(vals)
	var $first_bad = vals.len()
	var $i = 0
	while $i < vals.len() and $first_bad == vals.len() {
		if (vals.get($i) ?? 0) > 100 {
			$first_bad = $i
		}
		$i = $i + 1
	}
	expected = if (vals.is_empty()) Err(EmptyInput("a")) else if ($first_bad < vals.len()) Err(TooLarge(vals.get($first_bad) ?? 0)) else Ok(vals.map(|x| x + 1))
	if got != expected {
		crash "unannotated multi-tag try returned wrong result"
	}
	Star.mark!("unannotated multi-tag try")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys, rule, fail } = input
	if keys.len() > 40 {
		return Fuzz.reject
	}
	# The initial refcounted state's length depends on the input, so it is
	# built at run time on the heap rather than folded into a constant.
	initial_len = 24 + keys.len() % 7
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		map_try_shape!(input, shape)
		ListHoProbe.settled!(base, || "map_try on a ${ListHoProbe.name(shape)} list")
		keep_try!(input, shape, ListHoProbe.u64, 0, |x| x, ListHoProbe.heap_none, "U64")
		keep_try!(input, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text, "Str")
		keep_try!(input, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts, "List(Str)")
		keep_traced!(input, shape)
		ListHoProbe.settled!(base, || "keep_if_try on a ${ListHoProbe.name(shape)} list")
		fold_hash!(input, shape, ListHoProbe.u64, 0, |x| x, ListHoProbe.heap_none, "U64")
		fold_hash!(input, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text, "Str")
		fold_hash!(input, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts, "List(Str)")
		fold_traced!(input, shape)
		fold_pick!(input, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text, || Str.repeat("i", initial_len), 1)
		fold_pick!(input, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts, || [Str.repeat("i", initial_len), "j"], 2)
		zst!(keys, rule, fail, shape)
		ListHoProbe.settled!(base, || "fold_try on a ${ListHoProbe.name(shape)} list")
	}
	poisoned!(input)
	ListHoProbe.settled!(base, || "poisoned tries")
	multi_tag_try!(keys)
	ListHoProbe.settled!(base, || "unannotated multi-tag try")
	n = keys.len()
	f = first_fail(keys, ListHoProbe.u64, |x| x, fail)
	if n == 0 {
		Star.mark!("empty")
	} else if f == 0 {
		Star.mark!("first item fails")
	} else if f == n - 1 {
		Star.mark!("last item fails")
	} else if f == n {
		Star.mark!("no item fails")
	}
	if rule % 8 == 1 and f == n and n > 0 {
		Star.mark!("keep all")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8), U8, U8 -> Fuzz.Example(Input)
example = |name, keys, rule, fail| Fuzz.example({ name, revision: "1", make: || { keys, rule, fail } })

property = Fuzz.target_with!({
	name: "listHoTry",
	generator: { keys: ListHoProbe.small, rule: Fuzz.u8, fail: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], 2, 2),
		example("singleton fails", [5], 1, 1),
		example("singleton passes", [5], 1, 0),
		example("first item fails", [5, 1, 2, 3], 2, 2),
		example("last item fails", [1, 2, 3, 6, 7, 10], 2, 2),
		example("two failures", [1, 2, 5, 3, 10, 4], 2, 2),
		example("no failure keep all", ListHoProbe.ramp(16, 1), 1, 0),
		example("no failure keep some", ListHoProbe.ramp(16, 1), 2, 0),
		example("no failure keep none", ListHoProbe.ramp(9, 2), 0, 0),
		example("inline and heap", [0, 1, 4, 5, 8, 255, 12, 13, 18], 4, 3),
	],
}).with_goals(
	[
		"empty",
		"first item fails",
		"last item fails",
		"no item fails",
		"failed after progress",
		"keep all",
	]
		.concat(OraclePolicy.when_lss(["in place"], []))
		.concat([
			"shared all kept",
			"stopped at Err",
			"unannotated multi-tag try",
			"mutant:skipped Err",
			"mutant:last Err",
			"mutant:state before failure",
			"mutant:retained input",
			"mutant:copied owned input",
		]),
)

sample : U64 -> List(U64)
sample = |n| List.repeat(3.U64, n).map_with_index(|x, i| x + i)

target = Star.suite([
	property,
	Bench.workload({ name: "map_try all Ok", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.map_try(|x| Ok(x + 1)), max_growth: Linear }),
	Bench.in_place({ name: "keep_if_try unique", cases: ListHoProbe.sizes, setup: sample, update: |xs| xs.keep_if_try(|x| Ok(x % 2 == 1)) ?? [], max_growth: Linear }),
	Bench.workload({ name: "fold_try sum", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.fold_try(0, |s, x| Ok(s + x)), max_growth: Linear }),
	Bench.workload({ name: "map_try fail at 0", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.map_try(|x| if (x == 3) Err(0) else Ok(x)), max_growth: Constant }),
	Bench.workload({ name: "keep_if_try fail at 0", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.keep_if_try(|x| if (x == 3) Err(0) else Ok(True)), max_growth: Constant }),
	Bench.workload({ name: "fold_try fail at 0", cases: ListHoProbe.sizes, setup: sample, run: |xs| xs.fold_try(0, |_, x| if (x == 3) Err(0) else Ok(x)), max_growth: Constant }),
])
