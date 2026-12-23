app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import TryProbe exposing [Case, Out, Shape]

## The effectful Try combinators against the same word model as
## `elemsTryPure`.
##
## Every callback records an "ok callback" or "err callback" event and
## allocates exactly one fresh heap string, plus a list block when it keeps
## its argument. Each measured region registers trace rules for the exact
## number of events of each kind before it runs, and the region's
## allocation count independently pins the number of calls. The live
## allocation count right after the statement must account for every
## callback result and every uniquely owned payload the combinator
## discards. An aliased first result is compared against its description
## afterwards.
calls! : Str, U64 => {}
calls! = |event, n| if (n == 0) Star.forbidden!(event) else Star.count!(event, n)

once : Bool -> U64
once = |ran| if (ran) 1 else 0

on_ok! : Bool, U64, a => Out(a)
on_ok! = |keep, n, p| {
	Star.mark!("ok callback")
	{ kept: if (keep) [p] else [], tag: TryProbe.tag("O", n) }
}

on_err! : Bool, U64, a => Out(a)
on_err! = |keep, n, e| {
	Star.mark!("err callback")
	{ kept: if (keep) [e] else [], tag: TryProbe.tag("E", n) }
}

check_map_ok! : Case, Shape(a), Shape(b) => {}
check_map_ok! = |c, sa, sb|
	TryProbe.balanced!(
		"map_ok!",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			ok = c.first.ok
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"map_ok!",
				|| {
					calls!("ok callback", once(ok))
					calls!("err callback", 0)
					Try.map_ok!(t, |p| on_ok!(keep, n, p))
				},
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, |o| TryProbe.out_flat(o, sa.flat), sb.flat)
			expected = if (ok) (Bool.True, TryProbe.kept_ref(keep, (sa.ref)(c.first.spec)).append(TryProbe.tag("O", n))) else TryProbe.model(c.first, sa, sb)
			allocs = if (ok) TryProbe.cost(keep) else 0
			freed = if (ok and !keep) TryProbe.own(c, (sa.owned)(c.first.spec)) else 0
			TryProbe.verify!("map_ok!", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("map_ok!", held, c.first, sa, sb)
			if ok {
				TryProbe.defect!("mutant:unmapped", (Bool.True, (sa.ref)(c.first.spec)) == expected)
			}
		},
	)

check_map_err! : Case, Shape(a), Shape(b) => {}
check_map_err! = |c, sa, sb|
	TryProbe.balanced!(
		"map_err!",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			ok = c.first.ok
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"map_err!",
				|| {
					calls!("ok callback", 0)
					calls!("err callback", once(!ok))
					Try.map_err!(t, |e| on_err!(keep, n, e))
				},
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, sa.flat, |o| TryProbe.out_flat(o, sb.flat))
			expected = if (ok) TryProbe.model(c.first, sa, sb) else (Bool.False, TryProbe.kept_ref(keep, (sb.ref)(c.first.spec)).append(TryProbe.tag("E", n)))
			allocs = if (ok) 0 else TryProbe.cost(keep)
			freed = if (!ok and !keep) TryProbe.own(c, (sb.owned)(c.first.spec)) else 0
			TryProbe.verify!("map_err!", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("map_err!", held, c.first, sa, sb)
		},
	)

check_map_both! : Case, Shape(a), Shape(b) => {}
check_map_both! = |c, sa, sb|
	TryProbe.balanced!(
		"map_both!",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			ok = c.first.ok
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"map_both!",
				|| {
					calls!("ok callback", once(ok))
					calls!("err callback", once(!ok))
					Try.map_both!(t, |p| on_ok!(keep, n, p), |e| on_err!(keep, n, e))
				},
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, |o| TryProbe.out_flat(o, sa.flat), |o| TryProbe.out_flat(o, sb.flat))
			expected =
				if ok {
					(Bool.True, TryProbe.kept_ref(keep, (sa.ref)(c.first.spec)).append(TryProbe.tag("O", n)))
				} else {
					(Bool.False, TryProbe.kept_ref(keep, (sb.ref)(c.first.spec)).append(TryProbe.tag("E", n)))
				}
			freed = if (keep) 0 else TryProbe.own(c, TryProbe.owned(c.first, sa, sb))
			TryProbe.verify!("map_both!", got == expected, { before, after, stats: r.stats }, TryProbe.cost(keep), freed)
			TryProbe.check_held!("map_both!", held, c.first, sa, sb)
			if ok {
				Star.mark!("map_both! Ok")
			} else {
				Star.mark!("map_both! Err")
			}
		},
	)

pair! : Bool, U64, a, a => Out(a)
pair! = |keep, n, x, y| {
	Star.mark!("ok callback")
	{ kept: if (keep) [x, y] else [], tag: TryProbe.tag("O", n) }
}

check_map2! : Case, Shape(a), Shape(b) => {}
check_map2! = |c, sa, sb|
	TryProbe.balanced!(
		"map2!",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			other = TryProbe.second(c)
			both = c.first.ok and other.ok
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			u = TryProbe.fence!(TryProbe.build(other, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"map2!",
				|| {
					calls!("ok callback", once(both))
					Try.map2!(t, u, |x, y| pair!(keep, n, x, y))
				},
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, |o| TryProbe.out_flat(o, sa.flat), sb.flat)
			(expected, allocs, freed) =
				if !c.first.ok {
					Star.mark!("map2! first Err")
					(TryProbe.model(c.first, sa, sb), 0, TryProbe.owned(other, sa, sb))
				} else if !other.ok {
					Star.mark!("map2! second Err")
					(TryProbe.model(other, sa, sb), 0, TryProbe.own(c, (sa.owned)(c.first.spec)))
				} else {
					Star.mark!("map2! both Ok")
					released = if (keep) 0 else TryProbe.own(c, (sa.owned)(c.first.spec)) + (sa.owned)(other.spec)
					(
						(Bool.True, TryProbe.kept_ref(keep, (sa.ref)(c.first.spec).concat((sa.ref)(other.spec))).append(TryProbe.tag("O", n))),
						TryProbe.cost(keep),
						released,
					)
				}
			TryProbe.verify!("map2!", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("map2!", held, c.first, sa, sb)
			if !c.first.ok and !other.ok and (sb.ref)(c.first.spec) != (sb.ref)(other.spec) {
				TryProbe.defect!("mutant:second error wins", TryProbe.model(other, sa, sb) == expected)
			}
		},
	)

next! : Bool, Bool, U64, (U64 -> b), a => Try(Out(a), b)
next! = |go_ok, keep, n, fresh, p| {
	Star.mark!("ok callback")
	if (go_ok) Ok({ kept: if (keep) [p] else [], tag: TryProbe.tag("O", n) }) else Err(fresh(n))
}

check_join_map! : Case, Shape(a), Shape(b) => {}
check_join_map! = |c, sa, sb|
	TryProbe.balanced!(
		"join_map!",
		|| {
			keep = c.keep
			go_ok = c.go_ok
			n = c.salt.to_u64()
			ok = c.first.ok
			fresh = sb.fresh
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"join_map!",
				|| {
					calls!("ok callback", once(ok))
					Try.join_map!(t, |p| next!(go_ok, keep, n, fresh, p))
				},
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, |o| TryProbe.out_flat(o, sa.flat), sb.flat)
			(expected, allocs, freed) =
				if !ok {
					(TryProbe.model(c.first, sa, sb), 0, 0)
				} else if go_ok {
					Star.mark!("join_map! continues")
					((Bool.True, TryProbe.kept_ref(keep, (sa.ref)(c.first.spec)).append(TryProbe.tag("O", n))), TryProbe.cost(keep), if (keep) 0 else TryProbe.own(c, (sa.owned)(c.first.spec)))
				} else {
					Star.mark!("join_map! fails")
					((Bool.False, (sb.flat)((sb.fresh)(n))), sb.fresh_owned, TryProbe.own(c, (sa.owned)(c.first.spec)))
				}
			TryProbe.verify!("join_map!", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("join_map!", held, c.first, sa, sb)
		},
	)

recover! : Bool, Bool, U64, (U64 -> a), b => Try(a, Out(b))
recover! = |go_ok, keep, n, fresh, e| {
	Star.mark!("err callback")
	if (go_ok) Ok(fresh(n)) else Err({ kept: if (keep) [e] else [], tag: TryProbe.tag("E", n) })
}

check_on_err! : Case, Shape(a), Shape(b) => {}
check_on_err! = |c, sa, sb|
	TryProbe.balanced!(
		"on_err!",
		|| {
			keep = c.keep
			go_ok = c.go_ok
			n = c.salt.to_u64()
			ok = c.first.ok
			fresh = sa.fresh
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"on_err!",
				|| {
					calls!("err callback", once(!ok))
					Try.on_err!(t, |e| recover!(go_ok, keep, n, fresh, e))
				},
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, sa.flat, |o| TryProbe.out_flat(o, sb.flat))
			(expected, allocs, freed) =
				if ok {
					(TryProbe.model(c.first, sa, sb), 0, 0)
				} else if go_ok {
					Star.mark!("on_err! recovers")
					((Bool.True, (sa.flat)((sa.fresh)(n))), sa.fresh_owned, TryProbe.own(c, (sb.owned)(c.first.spec)))
				} else {
					Star.mark!("on_err! fails again")
					((Bool.False, TryProbe.kept_ref(keep, (sb.ref)(c.first.spec)).append(TryProbe.tag("E", n))), TryProbe.cost(keep), if (keep) 0 else TryProbe.own(c, (sb.owned)(c.first.spec)))
				}
			TryProbe.verify!("on_err!", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("on_err!", held, c.first, sa, sb)
		},
	)

Caught(a, b) : { oks : List(a), errs : List(b), tag : Str }

caught_ok! : Bool, U64, a => Caught(a, b)
caught_ok! = |keep, n, p| {
	Star.mark!("ok callback")
	{ oks: if (keep) [p] else [], errs: [], tag: TryProbe.tag("O", n) }
}

caught_err! : Bool, U64, b => Caught(a, b)
caught_err! = |keep, n, e| {
	Star.mark!("err callback")
	{ oks: [], errs: if (keep) [e] else [], tag: TryProbe.tag("E", n) }
}

check_catch! : Case, Shape(a), Shape(b) => {}
check_catch! = |c, sa, sb|
	TryProbe.balanced!(
		"catch!",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			ok = c.first.ok
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"catch!",
				|| {
					calls!("ok callback", once(ok))
					calls!("err callback", once(!ok))
					Try.catch!(t, |e| caught_err!(keep, n, e), |p| caught_ok!(keep, n, p))
				},
			)
			after = Star.live_alloc_count!()
			got = r.value.oks.fold([], |acc, x| acc.concat((sa.flat)(x))).concat(r.value.errs.fold([], |acc, x| acc.concat((sb.flat)(x)))).append(r.value.tag)
			expected =
				if ok {
					TryProbe.kept_ref(keep, (sa.ref)(c.first.spec)).append(TryProbe.tag("O", n))
				} else {
					TryProbe.kept_ref(keep, (sb.ref)(c.first.spec)).append(TryProbe.tag("E", n))
				}
			freed = if (keep) 0 else TryProbe.own(c, TryProbe.owned(c.first, sa, sb))
			TryProbe.verify!("catch!", got == expected, { before, after, stats: r.stats }, TryProbe.cost(keep), freed)
			TryProbe.check_held!("catch!", held, c.first, sa, sb)
		},
	)

## Unannotated inferred multi-tag Try (#13467), mixed bare/qualified nominal
## match (#13427), and Bool destructured binder vs bare False join (#13812).
NominalItem := [Num(U64), Text(Str), Empty]

classify_unannotated = |ok, spec, salt| {
	if ok {
		Ok(TryProbe.tag("M", salt))
	} else if spec.is_empty() {
		Err(EmptySpec)
	} else if spec.len() > 2 {
		Err(TooLong(spec.len()))
	} else {
		Err(HeapTag(TryProbe.tag("H", salt)))
	}
}

score_nominal : NominalItem -> U64
score_nominal = |item| match item {
	Text("") => 10
	NominalItem.Num(0) => 20
	Num(n) => (30.U64).plus_wrap(n)
	NominalItem.Text(s) => (40.U64).plus_wrap(s.count_utf8_bytes())
	Empty => 50
}

check_inferred_and_nominal! : Case => {}
check_inferred_and_nominal! = |c|
	TryProbe.balanced!(
		"inferred multi-tag!",
		|| {
			salt = c.salt.to_u64()
			(ok_flag, _) = (c.first.ok, c.salt)
			effective_ok = if (c.go_ok) ok_flag else False
			res = Star.measure!(
				"inferred multi-tag!",
				|| {
					base = classify_unannotated(effective_ok, c.first.spec, salt)
					mapped = Try.join_map!(
						base,
						|s| {
							Star.mark!("inferred ok callback")
							if (c.keep) Ok(NominalItem.Text(s)) else Err(Dropped(s))
						},
					)
					recovered = Try.on_err!(
						mapped,
						|e| match e {
							EmptySpec => Ok(NominalItem.Empty)
							TooLong(n) => Ok(NominalItem.Num(n))
							HeapTag(s) => Ok(NominalItem.Text(s))
							Dropped(_) => Ok(NominalItem.Num(0))
						},
					)
					Try.catch!(recovered, |_| 0.U64, |item| score_nominal(item))
				},
			)
			expected =
				if effective_ok {
					if c.keep {
						(40.U64).plus_wrap(TryProbe.tag("M", salt).count_utf8_bytes())
					} else {
						20
					}
				} else if c.first.spec.is_empty() {
					50
				} else if c.first.spec.len() > 2 {
					(30.U64).plus_wrap(c.first.spec.len())
				} else {
					(40.U64).plus_wrap(TryProbe.tag("H", salt).count_utf8_bytes())
				}
			if res.value != expected {
				crash "inferred multi-tag Try! / nominal match failed: got ${res.value.to_str()}, expected ${expected.to_str()}"
			}
			if !effective_ok and c.first.spec.is_empty() {
				TryProbe.defect!("mutant:multi-tag collapse!", 30 == expected)
			}
			Star.mark!("inferred multi-tag Try!")
		},
	)

run! : Case, Shape(a), Shape(b) => {}
run! = |c, sa, sb| {
	check_map_ok!(c, sa, sb)
	check_map_err!(c, sa, sb)
	check_map_both!(c, sa, sb)
	check_map2!(c, sa, sb)
	check_join_map!(c, sa, sb)
	check_on_err!(c, sa, sb)
	check_catch!(c, sa, sb)
}

test! : Case => Fuzz.Outcome
test! = |c| {
	if c.first.spec.len() > 5 or c.second.spec.len() > 5 or c.fallback.len() > 5 {
		return Fuzz.reject
	}
	run!(c, TryProbe.text, TryProbe.words)
	run!(c, TryProbe.words, TryProbe.text)
	run!(c, TryProbe.nested, TryProbe.words)
	check_inferred_and_nominal!(c)
	TryProbe.retain!(c)
	Fuzz.keep
}

goals : List(Str)
goals = [
	"map_ok!",
	"map_err!",
	"map_both!",
	"map_both! Ok",
	"map_both! Err",
	"map2!",
	"map2! first Err",
	"map2! second Err",
	"map2! both Ok",
	"join_map!",
	"join_map! continues",
	"join_map! fails",
	"on_err!",
	"on_err! recovers",
	"on_err! fails again",
	"catch!",
	"ok callback",
	"err callback",
	"shared",
	"unique",
	"inferred multi-tag Try!",
	"inferred ok callback",
	"mutant:extra call",
	"mutant:skipped call",
	"mutant:leaked payload",
	"mutant:double release",
	"mutant:alias write",
	"mutant:unmapped",
	"mutant:second error wins",
	"mutant:multi-tag collapse!",
]

target = Fuzz.target_with!({
	name: "elemsTryEffect",
	examples: TryProbe.cases.map(|(name, value)| Fuzz.example({ name, revision: "1", make: || value })),
	generator: TryProbe.case_gen,
	test!,
	show: Str.inspect,
}).with_goals(goals)
