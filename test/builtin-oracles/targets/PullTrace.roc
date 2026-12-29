import pf.Fuzz
import pf.Star
import OraclePolicy

## Independent observations for custom list-backed producers. Indexed items
## expose repeated and skipped pulls even when every payload is identical.
PullTrace :: {}.{
	Hint : Try(U64, [Unknown])
	Item : { index : U64, value : Str }
	Case : { items : List(Str), hint : Hint }
	Failure : [Correct, WrongLength, WrongIndex, WrongValue, WrongHint, OverBudget, Regrown]

	## Keep a deep snapshot and the original alive across the exercise.
	## Taking a fresh byte copy makes writes through an alias visible.
	exercise! : List(Str), (() => {}) => Fuzz.Outcome
	exercise! = |xs, run!| {
		if !valid(xs) {
			return Fuzz.reject
		}
		snapshot = xs.map(|s| s.to_utf8().map(|b| b))
		Star.expect_no_leaks!(run!)
		if xs.map(Str.to_utf8) != snapshot {
			crash "source changed during iteration"
		}
		Fuzz.keep
	}

	test! : Case, (U64, U64 -> Bool), (Case => {}) => Fuzz.Outcome
	test! = |case, valid_hint, run!| {
		match case.hint {
			Ok(k) if !valid_hint(case.items.len(), k) => return Fuzz.reject
			_ => {}
		}
		exercise!(case.items, || run!(case))
	}

	items : Fuzz.Generator(List(Str))
	items = Fuzz.list(Fuzz.map(Fuzz.list(Fuzz.u8, 64), Str.from_utf8_lossy), 80)

	valid : List(Str) -> Bool
	valid = |xs| xs.len() <= 80 and xs.all(|s| s.count_utf8_bytes() <= 256)

	generator : Fuzz.Generator(Case)
	generator = Fuzz.map2(
		items,
		Fuzz.u8,
		|xs, n| {
			hint = if (n == 255) Err(Unknown) else if (n >= 128) Ok(xs.len()) else Ok(xs.len() + n.to_u64())
			{ items: xs, hint }
		},
	)

	sample : List(Str)
	sample = ["", "duplicate", "duplicate", "é", Str.repeat("🦆", 12)]

	example : Str, List(Str), Hint -> Fuzz.Example(Case)
	example = |name, xs, hint| Fuzz.example({ name, revision: "1", make: || { items: xs, hint } })

	examples : List(Fuzz.Example(Case))
	examples = [
		example("empty", [], Ok(0)),
		example("empty unknown", [], Err(Unknown)),
		example("singleton", ["abc"], Ok(1)),
		example("known with duplicates", sample, Ok(sample.len())),
		example("unknown with duplicates", sample, Err(Unknown)),
		example("heap aliases", List.repeat(Str.repeat("x", 48), 80), Ok(80)),
		example("grow through reallocations", List.repeat("a", 80), Err(Unknown)),
	]

	goals : List(Str)
	goals = ["collect", "unknown", "exact", "empty", "repeated Done", "mutant:lost tail", "mutant:wrong value", "mutant:duplicate pull", "mutant:stale hint", "mutant:quadratic copying", "mutant:ignored hint"]

	hint_verdict : Hint, U64, Hint -> Failure
	hint_verdict = |start, k, observed| {
		remaining = match start {
			Ok(limit) if limit >= k => Ok(limit - k)
			_ => Err(Unknown)
		}
		if (observed == remaining) Correct else WrongHint
	}

	check_hint! : Hint, U64, Hint => {}
	check_hint! = |start, k, observed| {
		if hint_verdict(start, k, observed) != Correct {
			crash "hint ${Str.inspect(start)} after ${k.to_str()} pulls became ${Str.inspect(observed)}"
		}
		if k == 1 and start != observed {
			if hint_verdict(start, k, start) != WrongHint {
				crash "stale hint went undetected"
			}
			Star.mark!("mutant:stale hint")
		}
	}

	check_item! : List(Str), U64, Item => {}
	check_item! = |xs, index, item| {
		if item.index != index or xs.get(index) != Ok(item.value) {
			crash "wrong item at ${index.to_str()} in manual walk"
		}
	}

	# Each item can require a new step closure. Lists with an unknown or
	# underestimated length also pay for geometric capacity increases.
	# Include the initial reservation even when the source ends early.
	judge : List(Str), Hint, List(Item), U64, U64 -> Failure
	judge = |xs, hint, got, allocations, bytes| {
		n = xs.len()
		capacity = U64.max(n, hint ?? 0)
		if allocations > 8 * n + 16 or bytes > 768 * n + 64 * capacity + 1024 {
			return OverBudget
		}
		if n != got.len() {
			return WrongLength
		}
		for i in (0.U64).until(n) {
			item = got.get(i) ?? crash "missing result"
			if item.index != i {
				return WrongIndex
			}
			if xs.get(i) != Ok(item.value) {
				return WrongValue
			}
		}
		Correct
	}

	# A hint that bounds the item count lets collection reserve once. Step
	# closures may allocate, but the result buffer must never grow.
	regrowth : Hint, U64, U64 -> Failure
	regrowth = |hint, n, reallocs| match hint {
		Ok(k) if k >= n and reallocs > 0 => Regrown
		_ => Correct
	}

	check! : Case, List(Item), Star.Stats => {}
	check! = |case, got, stats| {
		xs = case.items
		n = xs.len()
		hint = case.hint
		verdict = judge(xs, hint, got, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs), OraclePolicy.measured_allocations(stats.requested_bytes))
		if verdict != Correct {
			crash "collect ${Str.inspect(case)}: ${Str.inspect(verdict)} got ${Str.inspect(got)}, ${Str.inspect(stats)}"
		}
		if regrowth(hint, n, stats.reallocs) != Correct {
			crash "collect ${Str.inspect(case)} grew its result despite an upper-bound hint: ${Str.inspect(stats)}"
		}
		match hint {
			Ok(k) if k >= n and n >= 2 => {
				if regrowth(hint, n, 1) != Regrown {
					crash "growth past an upper-bound hint went undetected"
				}
				Star.mark!("mutant:ignored hint")
			}
			_ => {}
		}
		match hint {
			Err(Unknown) => Star.mark!("unknown")
			Ok(k) if k == n => Star.mark!("exact")
			Ok(k) if k < n => Star.mark!("underestimate")
			Ok(_) => Star.mark!("overestimate")
		}
		if n == 0 {
			Star.mark!("empty")
		} else {
			if judge(xs, hint, got.drop_last(1), 0, 0) != WrongLength {
				crash "lost tail went undetected"
			}
			Star.mark!("mutant:lost tail")
			item = got.get(0) ?? crash "nonempty"
			changed = got.set(0, { index: 0, value: item.value.concat("!") }) ?? crash "nonempty"
			if judge(xs, hint, changed, 0, 0) != WrongValue {
				crash "wrong value went undetected"
			}
			Star.mark!("mutant:wrong value")
			if n > 1 {
				duplicate = got.set(1, item) ?? crash "two elements"
				if judge(xs, hint, duplicate, 0, 0) != WrongIndex {
					crash "duplicate pull went undetected"
				}
				Star.mark!("mutant:duplicate pull")
			}
			if n == 80 {
				# Copy a 32-byte record for every element in every prefix.
				if judge(xs, hint, got, n, 16 * n * (n + 1)) != OverBudget {
					crash "repeatedly copying the growing list went undetected"
				}
				Star.mark!("mutant:quadratic copying")
			}
		}
	}

	sizes : List(U64)
	sizes = [64, 128, 256, 512, 1024, 2048, 4096]
}
