import pf.Fuzz
import pf.Star
import OraclePolicy

## Payloads, references and ownership bookkeeping shared by the Try, Box and
## Bool targets. A payload is described by bytes. Each byte names one word:
## letter `a + b % 26`, length `b % 40`, so words of 24 or more bytes live
## on the heap and shorter ones are stored inline. A shape builds the same
## description as a string, a list of strings or a list of lists of strings,
## reports how many heap blocks a freshly built unique value owns, and
## flattens a value back to the words it holds. None of this uses Try.
TryProbe :: {}.{

	Shape(a) : {
		name : Str,
		make : List(U8) -> a,
		flat : a -> List(Str),
		ref : List(U8) -> List(Str),
		owned : List(U8) -> U64,
		fresh : U64 -> a,
		fresh_owned : U64,
	}

	word : U8 -> Str
	word = |b| {
		letter = Str.from_utf8([97 + b % 26]) ?? "?"
		letter.repeat((b % 40).to_u64())
	}

	heap : U8 -> U64
	heap = |b| if (b % 40 > 23) 1 else 0

	total : List(U8) -> U64
	total = |spec| spec.fold(0, |n, b| n + (b % 40).to_u64())

	## A distinct heap string for every call site. Its length depends on a
	## runtime value so the optimizer cannot share one static copy.
	fresh_str : U64 -> Str
	fresh_str = |n| "F".repeat(32 + n % 8)

	chunks : List(U8) -> List(List(U8))
	chunks = |spec|
		spec.fold(
			[],
			|acc, b|
				match acc.last() {
					Ok(last) if last.len() < 2 => acc.drop_last(1).append(last.append(b))
					_ => acc.append([b])
				},
		)

	text : Shape(Str)
	text = {
		name: "Str",
		make: |spec| Str.join_with(spec.map(word), ""),
		flat: |s| [s],
		ref: |spec| [Str.join_with(spec.map(word), "")],
		owned: |spec| if (total(spec) > 23) 1 else 0,
		fresh: fresh_str,
		fresh_owned: 1,
	}

	words : Shape(List(Str))
	words = {
		name: "List(Str)",
		make: |spec| spec.map(word),
		flat: |xs| xs,
		ref: |spec| spec.map(word),
		owned: |spec| (if (spec.is_empty()) 0 else 1) + spec.fold(0, |n, b| n + heap(b)),
		fresh: |n| [fresh_str(n)],
		fresh_owned: 2,
	}

	nested : Shape(List(List(Str)))
	nested = {
		name: "List(List(Str))",
		make: |spec| chunks(spec).map(|c| c.map(word)),
		flat: |xss| xss.fold([], |acc, xs| acc.concat(xs)),
		ref: |spec| spec.map(word),
		owned: |spec| (if (spec.is_empty()) 0 else 1) + chunks(spec).len() + spec.fold(0, |n, b| n + heap(b)),
		fresh: |n| [[fresh_str(n)]],
		fresh_owned: 3,
	}

	spec_gen : Fuzz.Generator(List(U8))
	spec_gen = Fuzz.list(Fuzz.u8, 5)

	## Pass a value through the measurement host boundary so it is fully
	## built before the next statement. The optimizer cannot sink its
	## construction into a later measured region or drop unused parts.
	fence! : a => a
	fence! = |value| Star.measure!("input", || value).value

	## Every run borrows the case: `test!` keeps owning it until all runs are
	## done, so a run's baseline never sees the case's own blocks released.
	## Without this the last run may legitimately receive the final reference
	## to a field and release it early, which is not the combinator's doing.
	retain! : Case => {}
	retain! = |c| {
		kept = fence!(c)
		if kept.first.spec.len() + kept.second.spec.len() + kept.fallback.len() > 15 {
			crash "the case grew while the runs borrowed it"
		}
	}

	## Allocator observations around one statement: the live count read
	## immediately before and after, and the statement's own region.
	Obs : { before : U64, after : U64, stats : Star.Stats }

	Failure : [Correct, WrongResult, WrongCalls, Leaked, OverReleased, AliasChanged]

	## `allocs` is the exact number of heap blocks the statement must
	## allocate (the callbacks' own results; a combinator allocates
	## nothing itself). `freed` is the number of blocks of uniquely owned
	## inputs the statement discards and must release before it ends.
	judge : Bool, Obs, U64, U64 -> Failure
	judge = |matches, obs, allocs, freed| {
		if !matches {
			return WrongResult
		}
		if obs.stats.allocs != allocs or obs.stats.reallocs != 0 {
			return WrongCalls
		}
		# after == before + allocs - freed, rearranged so no side can underflow
		# when an input the case expected to release was never allocated.
		if obs.after + freed > obs.before + allocs {
			return Leaked
		}
		if obs.after + freed < obs.before + allocs {
			return OverReleased
		}
		Correct
	}

	## Crash unless the observation is correct, then show that the same
	## judge rejects an extra callback call, a skipped release and an
	## extra release of the same statement.
	verify! : Str, Bool, Obs, U64, U64 => {}
	verify! = |label, matches, obs, allocs, freed| {
		checked_obs = {
			..obs,
			stats: {
				..obs.stats,
				allocs: OraclePolicy.when_lss(obs.stats.allocs, allocs),
				reallocs: OraclePolicy.measured_allocations(obs.stats.reallocs),
			},
		}
		reason = judge(matches, checked_obs, allocs, freed)
		if reason != Correct {
			crash "${label}: ${Str.inspect(reason)} (expected ${allocs.to_str()} allocations and ${freed.to_str()} releases; before ${obs.before.to_str()}, after ${obs.after.to_str()}, region ${Str.inspect(obs.stats)})"
		}
		if judge(matches, { ..obs, stats: { ..obs.stats, allocs: obs.stats.allocs + 1 } }, allocs, freed) != WrongCalls {
			crash "${label}: an extra callback call went undetected"
		}
		Star.mark!("mutant:extra call")
		if allocs > 0 {
			if judge(matches, { ..obs, stats: { ..obs.stats, allocs: obs.stats.allocs - 1 } }, allocs, freed) != WrongCalls {
				crash "${label}: a skipped callback call went undetected"
			}
			Star.mark!("mutant:skipped call")
		}
		if freed > 0 {
			if judge(matches, { ..obs, after: obs.after + freed }, allocs, freed) != Leaked {
				crash "${label}: a discarded payload that was never released went undetected"
			}
			Star.mark!("mutant:leaked payload")
		}
		if obs.after > 0 {
			if judge(matches, { ..obs, after: obs.after - 1 }, allocs, freed) != OverReleased {
				crash "${label}: an extra release went undetected"
			}
			Star.mark!("mutant:double release")
		}
		{}
	}

	## A retained alias must still hold exactly the words it was built from.
	held! : Str, List(Str), List(Str) => {}
	held! = |label, actual, expected| {
		if actual != expected {
			crash "${label}: ${Str.inspect(AliasChanged)}: a retained alias now holds ${Str.inspect(actual)} instead of ${Str.inspect(expected)}"
		}
		if !expected.is_empty() {
			if expected.drop_last(1) == expected {
				crash "${label}: a truncated alias went undetected"
			}
			Star.mark!("mutant:alias write")
		}
		Star.mark!("shared")
	}

	## Every case runs inside its own baseline: everything it built must be
	## released by the time it returns.
	balanced! : Str, (() => {}) => {}
	balanced! = |label, body!| {
		base = Star.live_alloc_count!()
		body!()
		now = Star.live_alloc_count!()
		if now > base {
			crash "${label}: ${(now - base).to_str()} allocations outstanding after the case (expected none)"
		}
		if now < base {
			crash "${label}: ${(base - now).to_str()} allocations released that the case did not own"
		}
	}

	Pick : { ok : Bool, spec : List(U8) }

	Case : { first : Pick, second : Pick, fallback : List(U8), keep : Bool, go_ok : Bool, same : Bool, shared : Bool, salt : U8 }

	Out(a) : { kept : List(a), tag : Str }

	flag : Fuzz.Generator(Bool)
	flag = Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1)

	pick_gen : Fuzz.Generator(Pick)
	pick_gen = { ok: flag, spec: spec_gen }.Fuzz

	case_gen : Fuzz.Generator(Case)
	case_gen = {
		first: pick_gen,
		second: pick_gen,
		fallback: spec_gen,
		keep: flag,
		go_ok: flag,
		same: flag,
		shared: flag,
		salt: Fuzz.u8,
	}.Fuzz

	own : Case, U64 -> U64
	own = |c, n| if (c.shared) 0 else n

	second : Case -> Pick
	second = |c| if (c.same) { ok: c.second.ok, spec: c.first.spec } else c.second

	build : Pick, Shape(a), Shape(b) -> Try(a, b)
	build = |pick, sa, sb| if (pick.ok) Ok((sa.make)(pick.spec)) else Err((sb.make)(pick.spec))

	model : Pick, Shape(a), Shape(b) -> (Bool, List(Str))
	model = |pick, sa, sb| if (pick.ok) (Bool.True, (sa.ref)(pick.spec)) else (Bool.False, (sb.ref)(pick.spec))

	owned : Pick, Shape(a), Shape(b) -> U64
	owned = |pick, sa, sb| if (pick.ok) (sa.owned)(pick.spec) else (sb.owned)(pick.spec)

	flat_try : Try(x, y), (x -> List(Str)), (y -> List(Str)) -> (Bool, List(Str))
	flat_try = |t, fx, fy|
		match t {
			Ok(x) => (Bool.True, fx(x))
			Err(y) => (Bool.False, fy(y))
		}

	out_flat : Out(a), (a -> List(Str)) -> List(Str)
	out_flat = |o, f| o.kept.fold([], |acc, x| acc.concat(f(x))).append(o.tag)

	tag : Str, U64 -> Str
	tag = |letter, n| letter.repeat(32 + n % 8)

	cost : Bool -> U64
	cost = |keep| if (keep) 2 else 1

	kept_ref : Bool, List(Str) -> List(Str)
	kept_ref = |keep, ws| if (keep) ws else []

	check_held! : Str, Try(Try(a, b), {}), Pick, Shape(a), Shape(b) => {}
	check_held! = |label, held, pick, sa, sb|
		match held {
			Ok(alias) => {
				(variant, ws) = flat_try(alias, sa.flat, sb.flat)
				if variant != pick.ok {
					crash "${label}: a retained alias changed variant"
				}
				held!(label, ws, model(pick, sa, sb).1)
			}
			Err(_) => Star.mark!("unique")
		}

	## A defect the target must reject on this input.
	defect! : Str, Bool => {}
	defect! = |goal, accepted| {
		if accepted {
			crash "${goal} went undetected"
		}
		Star.mark!(goal)
	}

	choose : Bool, List(U8) -> Pick
	choose = |ok, spec| { ok, spec }

	## 30, 31, 27 and 39 make heap words; 3, 5 and 23 inline ones; 0 an empty one.
	cases : List((Str, Case))
	cases = [
		("ok unique heap", { first: choose(Bool.True, [30, 31]), second: choose(Bool.True, [27]), fallback: [39], keep: Bool.False, go_ok: Bool.True, same: Bool.False, shared: Bool.False, salt: 1 }),
		("err unique heap", { first: choose(Bool.False, [30, 3]), second: choose(Bool.True, [27]), fallback: [39, 39], keep: Bool.False, go_ok: Bool.False, same: Bool.False, shared: Bool.False, salt: 2 }),
		("ok shared kept", { first: choose(Bool.True, [24, 25, 26]), second: choose(Bool.True, [27, 1]), fallback: [5], keep: Bool.True, go_ok: Bool.False, same: Bool.False, shared: Bool.True, salt: 3 }),
		("err shared kept", { first: choose(Bool.False, [24, 65]), second: choose(Bool.False, [28]), fallback: [], keep: Bool.True, go_ok: Bool.True, same: Bool.False, shared: Bool.True, salt: 4 }),
		("both err first wins", { first: choose(Bool.False, [25]), second: choose(Bool.False, [26]), fallback: [30], keep: Bool.False, go_ok: Bool.False, same: Bool.False, shared: Bool.False, salt: 5 }),
		("equal pair", { first: choose(Bool.True, [33, 2, 34]), second: choose(Bool.True, []), fallback: [30], keep: Bool.True, go_ok: Bool.True, same: Bool.True, shared: Bool.False, salt: 6 }),
		("variant differs", { first: choose(Bool.True, [33, 2]), second: choose(Bool.False, []), fallback: [30], keep: Bool.False, go_ok: Bool.True, same: Bool.True, shared: Bool.True, salt: 7 }),
		("empty payloads", { first: choose(Bool.True, []), second: choose(Bool.False, []), fallback: [], keep: Bool.False, go_ok: Bool.False, same: Bool.False, shared: Bool.False, salt: 0 }),
		("empty error", { first: choose(Bool.False, []), second: choose(Bool.True, []), fallback: [7], keep: Bool.True, go_ok: Bool.True, same: Bool.False, shared: Bool.True, salt: 3 }),
		("inline only", { first: choose(Bool.False, [3, 5, 23]), second: choose(Bool.True, [0]), fallback: [3], keep: Bool.True, go_ok: Bool.True, same: Bool.False, shared: Bool.False, salt: 255 }),
		("inner err", { first: choose(Bool.True, [30, 0, 31, 1, 39]), second: choose(Bool.False, [32]), fallback: [24], keep: Bool.False, go_ok: Bool.False, same: Bool.False, shared: Bool.True, salt: 8 }),
	]

}
