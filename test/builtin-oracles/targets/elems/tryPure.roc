app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import TryProbe exposing [Case, Out, Pick, Shape]

## The pure Try combinators against a match-free word model.
##
## A case picks two results (variant plus payload description), a fallback,
## and flags for whether callbacks keep their argument, whether a callback
## that can fail succeeds, whether the second result repeats the first's
## payload, and whether the first result stays aliased. Every combinator then
## runs on three payload shapes: Str with List(Str) errors, List(Str) with
## Str errors, and List(List(Str)) with List(Str) errors.
##
## Each callback allocates exactly one fresh heap string, plus one list
## block when it keeps its argument, so the measured region's allocation
## count is the exact number of callback calls. A combinator allocates
## nothing of its own. The live allocation count read right after the
## statement must equal the count before it, plus the callback results,
## minus every uniquely owned payload the combinator discards. An aliased
## first result is released by nobody and compared against its description
## afterwards.
check_is_ok! : Case, Shape(a), Shape(b) => {}
check_is_ok! = |c, sa, sb|
	TryProbe.balanced!(
		"is_ok",
		|| {
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("is_ok", || Try.is_ok(t))
			after = Star.live_alloc_count!()
			TryProbe.verify!("is_ok", r.value == c.first.ok, { before, after, stats: r.stats }, 0, TryProbe.own(c, TryProbe.owned(c.first, sa, sb)))
			TryProbe.check_held!("is_ok", held, c.first, sa, sb)
			TryProbe.defect!("mutant:inverted test", !r.value == c.first.ok)
		},
	)

check_is_err! : Case, Shape(a), Shape(b) => {}
check_is_err! = |c, sa, sb|
	TryProbe.balanced!(
		"is_err",
		|| {
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("is_err", || Try.is_err(t))
			after = Star.live_alloc_count!()
			TryProbe.verify!("is_err", r.value != c.first.ok, { before, after, stats: r.stats }, 0, TryProbe.own(c, TryProbe.owned(c.first, sa, sb)))
			TryProbe.check_held!("is_err", held, c.first, sa, sb)
		},
	)

check_ok_or! : Case, Shape(a), Shape(b) => {}
check_ok_or! = |c, sa, sb|
	TryProbe.balanced!(
		"ok_or",
		|| {
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			fallback = TryProbe.fence!((sa.make)(c.fallback))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("ok_or", || Try.ok_or(t, fallback))
			after = Star.live_alloc_count!()
			expected = if (c.first.ok) (sa.ref)(c.first.spec) else (sa.ref)(c.fallback)
			freed = if (c.first.ok) (sa.owned)(c.fallback) else TryProbe.own(c, (sb.owned)(c.first.spec))
			TryProbe.verify!("ok_or", (sa.flat)(r.value) == expected, { before, after, stats: r.stats }, 0, freed)
			TryProbe.check_held!("ok_or", held, c.first, sa, sb)
			if c.first.ok and (sa.ref)(c.fallback) != expected {
				TryProbe.defect!("mutant:fallback always", (sa.ref)(c.fallback) == expected)
			}
		},
	)

check_err_or! : Case, Shape(a), Shape(b) => {}
check_err_or! = |c, sa, sb|
	TryProbe.balanced!(
		"err_or",
		|| {
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			fallback = TryProbe.fence!((sb.make)(c.fallback))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("err_or", || Try.err_or(t, fallback))
			after = Star.live_alloc_count!()
			expected = if (c.first.ok) (sb.ref)(c.fallback) else (sb.ref)(c.first.spec)
			freed = if (c.first.ok) TryProbe.own(c, (sa.owned)(c.first.spec)) else (sb.owned)(c.fallback)
			TryProbe.verify!("err_or", (sb.flat)(r.value) == expected, { before, after, stats: r.stats }, 0, freed)
			TryProbe.check_held!("err_or", held, c.first, sa, sb)
		},
	)

check_map_ok! : Case, Shape(a), Shape(b) => {}
check_map_ok! = |c, sa, sb|
	TryProbe.balanced!(
		"map_ok",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("map_ok", || Try.map_ok(t, |p| { kept: if (keep) [p] else [], tag: TryProbe.tag("O", n) }))
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, |o| TryProbe.out_flat(o, sa.flat), sb.flat)
			expected = if (c.first.ok) (Bool.True, TryProbe.kept_ref(keep, (sa.ref)(c.first.spec)).append(TryProbe.tag("O", n))) else TryProbe.model(c.first, sa, sb)
			allocs = if (c.first.ok) TryProbe.cost(keep) else 0
			freed = if (c.first.ok and !keep) TryProbe.own(c, (sa.owned)(c.first.spec)) else 0
			TryProbe.verify!("map_ok", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("map_ok", held, c.first, sa, sb)
			if c.first.ok {
				TryProbe.defect!("mutant:unmapped", (Bool.True, (sa.ref)(c.first.spec)) == expected)
			}
		},
	)

check_map_err! : Case, Shape(a), Shape(b) => {}
check_map_err! = |c, sa, sb|
	TryProbe.balanced!(
		"map_err",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("map_err", || Try.map_err(t, |e| { kept: if (keep) [e] else [], tag: TryProbe.tag("E", n) }))
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, sa.flat, |o| TryProbe.out_flat(o, sb.flat))
			expected = if (c.first.ok) TryProbe.model(c.first, sa, sb) else (Bool.False, TryProbe.kept_ref(keep, (sb.ref)(c.first.spec)).append(TryProbe.tag("E", n)))
			allocs = if (c.first.ok) 0 else TryProbe.cost(keep)
			freed = if (!c.first.ok and !keep) TryProbe.own(c, (sb.owned)(c.first.spec)) else 0
			TryProbe.verify!("map_err", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("map_err", held, c.first, sa, sb)
		},
	)

check_map_both! : Case, Shape(a), Shape(b) => {}
check_map_both! = |c, sa, sb|
	TryProbe.balanced!(
		"map_both",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"map_both",
				|| Try.map_both(t, |p| { kept: if (keep) [p] else [], tag: TryProbe.tag("O", n) }, |e| { kept: if (keep) [e] else [], tag: TryProbe.tag("E", n) }),
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, |o| TryProbe.out_flat(o, sa.flat), |o| TryProbe.out_flat(o, sb.flat))
			expected =
				if c.first.ok {
					(Bool.True, TryProbe.kept_ref(keep, (sa.ref)(c.first.spec)).append(TryProbe.tag("O", n)))
				} else {
					(Bool.False, TryProbe.kept_ref(keep, (sb.ref)(c.first.spec)).append(TryProbe.tag("E", n)))
				}
			freed = if (keep) 0 else TryProbe.own(c, TryProbe.owned(c.first, sa, sb))
			TryProbe.verify!("map_both", got == expected, { before, after, stats: r.stats }, TryProbe.cost(keep), freed)
			TryProbe.check_held!("map_both", held, c.first, sa, sb)
			if c.first.ok {
				Star.mark!("map_both Ok")
			} else {
				Star.mark!("map_both Err")
			}
		},
	)

check_map2! : Case, Shape(a), Shape(b) => {}
check_map2! = |c, sa, sb|
	TryProbe.balanced!(
		"map2",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			other = TryProbe.second(c)
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			u = TryProbe.fence!(TryProbe.build(other, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("map2", || Try.map2(t, u, |x, y| { kept: if (keep) [x, y] else [], tag: TryProbe.tag("O", n) }))
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, |o| TryProbe.out_flat(o, sa.flat), sb.flat)
			(expected, allocs, freed) =
				if !c.first.ok {
					Star.mark!("map2 first Err")
					(TryProbe.model(c.first, sa, sb), 0, TryProbe.owned(other, sa, sb))
				} else if !other.ok {
					Star.mark!("map2 second Err")
					(TryProbe.model(other, sa, sb), 0, TryProbe.own(c, (sa.owned)(c.first.spec)))
				} else {
					Star.mark!("map2 both Ok")
					released = if (keep) 0 else TryProbe.own(c, (sa.owned)(c.first.spec)) + (sa.owned)(other.spec)
					(
						(Bool.True, TryProbe.kept_ref(keep, (sa.ref)(c.first.spec).concat((sa.ref)(other.spec))).append(TryProbe.tag("O", n))),
						TryProbe.cost(keep),
						released,
					)
				}
			TryProbe.verify!("map2", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("map2", held, c.first, sa, sb)
			if !c.first.ok and !other.ok and (sb.ref)(c.first.spec) != (sb.ref)(other.spec) {
				TryProbe.defect!("mutant:second error wins", TryProbe.model(other, sa, sb) == expected)
			}
		},
	)

check_join_map! : Case, Shape(a), Shape(b) => {}
check_join_map! = |c, sa, sb|
	TryProbe.balanced!(
		"join_map",
		|| {
			keep = c.keep
			go_ok = c.go_ok
			n = c.salt.to_u64()
			fresh = sb.fresh
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"join_map",
				|| Try.join_map(t, |p| if (go_ok) Ok({ kept: if (keep) [p] else [], tag: TryProbe.tag("O", n) }) else Err(fresh(n))),
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, |o| TryProbe.out_flat(o, sa.flat), sb.flat)
			(expected, allocs, freed) =
				if !c.first.ok {
					(TryProbe.model(c.first, sa, sb), 0, 0)
				} else if go_ok {
					Star.mark!("join_map continues")
					((Bool.True, TryProbe.kept_ref(keep, (sa.ref)(c.first.spec)).append(TryProbe.tag("O", n))), TryProbe.cost(keep), if (keep) 0 else TryProbe.own(c, (sa.owned)(c.first.spec)))
				} else {
					Star.mark!("join_map fails")
					((Bool.False, (sb.flat)((sb.fresh)(n))), sb.fresh_owned, TryProbe.own(c, (sa.owned)(c.first.spec)))
				}
			TryProbe.verify!("join_map", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("join_map", held, c.first, sa, sb)
		},
	)

check_join! : Case, Shape(a), Shape(b) => {}
check_join! = |c, sa, sb|
	TryProbe.balanced!(
		"join",
		|| {
			other = TryProbe.second(c)
			nested = TryProbe.fence!(if (c.first.ok) Ok(TryProbe.build(other, sa, sb)) else Err((sb.make)(c.first.spec)))
			held = if (c.shared) Ok(nested) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("join", || Try.join(nested))
			after = Star.live_alloc_count!()
			expected = if (c.first.ok) TryProbe.model(other, sa, sb) else TryProbe.model(c.first, sa, sb)
			TryProbe.verify!("join", TryProbe.flat_try(r.value, sa.flat, sb.flat) == expected, { before, after, stats: r.stats }, 0, 0)
			match held {
				Ok(alias) => {
					(variant, ws) = TryProbe.flat_try(alias, |inner| TryProbe.flat_try(inner, sa.flat, sb.flat).1, sb.flat)
					if variant != c.first.ok {
						crash "join: a retained alias changed variant"
					}
					TryProbe.held!("join", ws, if (c.first.ok) TryProbe.model(other, sa, sb).1 else (sb.ref)(c.first.spec))
				}
				Err(_) => Star.mark!("unique")
			}
			if c.first.ok and !other.ok {
				Star.mark!("join inner Err")
				TryProbe.defect!("mutant:outer Ok kept", (Bool.True, (sb.ref)(other.spec)) == expected)
			}
		},
	)

check_on_err! : Case, Shape(a), Shape(b) => {}
check_on_err! = |c, sa, sb|
	TryProbe.balanced!(
		"on_err",
		|| {
			keep = c.keep
			go_ok = c.go_ok
			n = c.salt.to_u64()
			fresh = sa.fresh
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"on_err",
				|| Try.on_err(t, |e| if (go_ok) Ok(fresh(n)) else Err({ kept: if (keep) [e] else [], tag: TryProbe.tag("E", n) })),
			)
			after = Star.live_alloc_count!()
			got = TryProbe.flat_try(r.value, sa.flat, |o| TryProbe.out_flat(o, sb.flat))
			(expected, allocs, freed) =
				if c.first.ok {
					(TryProbe.model(c.first, sa, sb), 0, 0)
				} else if go_ok {
					Star.mark!("on_err recovers")
					((Bool.True, (sa.flat)((sa.fresh)(n))), sa.fresh_owned, TryProbe.own(c, (sb.owned)(c.first.spec)))
				} else {
					Star.mark!("on_err fails again")
					((Bool.False, TryProbe.kept_ref(keep, (sb.ref)(c.first.spec)).append(TryProbe.tag("E", n))), TryProbe.cost(keep), if (keep) 0 else TryProbe.own(c, (sb.owned)(c.first.spec)))
				}
			TryProbe.verify!("on_err", got == expected, { before, after, stats: r.stats }, allocs, freed)
			TryProbe.check_held!("on_err", held, c.first, sa, sb)
		},
	)

Caught(a, b) : { oks : List(a), errs : List(b), tag : Str }

check_catch! : Case, Shape(a), Shape(b) => {}
check_catch! = |c, sa, sb|
	TryProbe.balanced!(
		"catch",
		|| {
			keep = c.keep
			n = c.salt.to_u64()
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!(
				"catch",
				|| Try.catch(t, |e| { oks: [], errs: if (keep) [e] else [], tag: TryProbe.tag("E", n) }, |p| { oks: if (keep) [p] else [], errs: [], tag: TryProbe.tag("O", n) }),
			)
			after = Star.live_alloc_count!()
			got = r.value.oks.fold([], |acc, x| acc.concat((sa.flat)(x))).concat(r.value.errs.fold([], |acc, x| acc.concat((sb.flat)(x)))).append(r.value.tag)
			expected =
				if c.first.ok {
					TryProbe.kept_ref(keep, (sa.ref)(c.first.spec)).append(TryProbe.tag("O", n))
				} else {
					TryProbe.kept_ref(keep, (sb.ref)(c.first.spec)).append(TryProbe.tag("E", n))
				}
			freed = if (keep) 0 else TryProbe.own(c, TryProbe.owned(c.first, sa, sb))
			TryProbe.verify!("catch", got == expected, { before, after, stats: r.stats }, TryProbe.cost(keep), freed)
			TryProbe.check_held!("catch", held, c.first, sa, sb)
			TryProbe.defect!("mutant:swapped handlers", got == (if (c.first.ok) [TryProbe.tag("E", n)] else [TryProbe.tag("O", n)]))
		},
	)

check_is_eq! : Case, Shape(a), Shape(b) => {}
	where [a.is_eq : a, a -> Bool, b.is_eq : b, b -> Bool]
check_is_eq! = |c, sa, sb|
	TryProbe.balanced!(
		"is_eq",
		|| {
			other = TryProbe.second(c)
			t = TryProbe.fence!(TryProbe.build(c.first, sa, sb))
			u = TryProbe.fence!(TryProbe.build(other, sa, sb))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("is_eq", || Try.is_eq(t, u))
			after = Star.live_alloc_count!()
			expected = TryProbe.model(c.first, sa, sb) == TryProbe.model(other, sa, sb)
			freed = TryProbe.own(c, TryProbe.owned(c.first, sa, sb)) + TryProbe.owned(other, sa, sb)
			TryProbe.verify!("is_eq", r.value == expected, { before, after, stats: r.stats }, 0, freed)
			TryProbe.check_held!("is_eq", held, c.first, sa, sb)
			if expected {
				Star.mark!("is_eq equal")
			} else if c.first.spec == other.spec {
				Star.mark!("is_eq variant differs")
				if (sa.ref)(c.first.spec) == (sb.ref)(c.first.spec) {
					# Comparing payloads alone would call these equal.
					TryProbe.defect!("mutant:payload-only equality", expected)
				}
			}
		},
	)

## collapse needs one payload type for both variants. The Err payload comes
## from the second description, so returning the wrong side is visible.
check_collapse! : Case, Shape(a) => {}
check_collapse! = |c, sa|
	TryProbe.balanced!(
		"collapse",
		|| {
			spec = if (c.first.ok) c.first.spec else TryProbe.second(c).spec
			t = TryProbe.fence!(if (c.first.ok) Ok((sa.make)(c.first.spec)) else Err((sa.make)(spec)))
			held = if (c.shared) Ok(t) else Err({})
			before = Star.live_alloc_count!()
			r = Star.measure!("collapse", || Try.collapse(t))
			after = Star.live_alloc_count!()
			TryProbe.verify!("collapse", (sa.flat)(r.value) == (sa.ref)(spec), { before, after, stats: r.stats }, 0, 0)
			match held {
				Ok(alias) => TryProbe.held!("collapse", (sa.flat)(Try.collapse(alias)), (sa.ref)(spec))
				Err(_) => Star.mark!("unique")
			}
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
		"inferred multi-tag",
		|| {
			salt = c.salt.to_u64()
			(ok_flag, _) = (c.first.ok, c.salt)
			effective_ok = if (c.go_ok) ok_flag else False
			res = Star.measure!(
				"inferred multi-tag",
				|| {
					base = classify_unannotated(effective_ok, c.first.spec, salt)
					mapped = Try.join_map(
						base,
						|s| if (c.keep) Ok(NominalItem.Text(s)) else Err(Dropped(s)),
					)
					recovered = Try.on_err(
						mapped,
						|e| match e {
							EmptySpec => Ok(NominalItem.Empty)
							TooLong(n) => Ok(NominalItem.Num(n))
							HeapTag(s) => Ok(NominalItem.Text(s))
							Dropped(_) => Ok(NominalItem.Num(0))
						},
					)
					Try.catch(recovered, |_| 0.U64, score_nominal)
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
				crash "inferred multi-tag Try / nominal match failed: got ${res.value.to_str()}, expected ${expected.to_str()}"
			}
			if !effective_ok and c.first.spec.is_empty() {
				TryProbe.defect!("mutant:multi-tag collapse", 30 == expected)
			}
			Star.mark!("inferred multi-tag Try")
		},
	)

run! : Case, Shape(a), Shape(b) => {}
	where [a.is_eq : a, a -> Bool, b.is_eq : b, b -> Bool]
run! = |c, sa, sb| {
	check_is_ok!(c, sa, sb)
	check_is_err!(c, sa, sb)
	check_ok_or!(c, sa, sb)
	check_err_or!(c, sa, sb)
	check_map_ok!(c, sa, sb)
	check_map_err!(c, sa, sb)
	check_map_both!(c, sa, sb)
	check_map2!(c, sa, sb)
	check_join_map!(c, sa, sb)
	check_join!(c, sa, sb)
	check_on_err!(c, sa, sb)
	check_catch!(c, sa, sb)
	check_is_eq!(c, sa, sb)
	check_collapse!(c, sa)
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
	if c.first.spec.any(|b| b % 40 > 23) {
		Star.mark!("heap payload")
	}
	if !c.first.spec.is_empty() and c.first.spec.all(|b| b % 40 <= 23) {
		Star.mark!("inline payload")
	}
	Fuzz.keep
}

goals : List(Str)
goals = [
	"is_ok",
	"is_err",
	"ok_or",
	"err_or",
	"map_ok",
	"map_err",
	"map_both",
	"map_both Ok",
	"map_both Err",
	"map2",
	"map2 first Err",
	"map2 second Err",
	"map2 both Ok",
	"join_map",
	"join_map continues",
	"join_map fails",
	"join",
	"join inner Err",
	"on_err",
	"on_err recovers",
	"on_err fails again",
	"catch",
	"is_eq",
	"is_eq equal",
	"is_eq variant differs",
	"collapse",
	"shared",
	"unique",
	"heap payload",
	"inline payload",
	"inferred multi-tag Try",
	"mutant:extra call",
	"mutant:skipped call",
	"mutant:leaked payload",
	"mutant:double release",
	"mutant:alias write",
	"mutant:inverted test",
	"mutant:fallback always",
	"mutant:unmapped",
	"mutant:second error wins",
	"mutant:outer Ok kept",
	"mutant:swapped handlers",
	"mutant:payload-only equality",
	"mutant:multi-tag collapse",
]

target = Fuzz.target_with!({
	name: "elemsTryPure",
	examples: TryProbe.cases.map(|(name, value)| Fuzz.example({ name, revision: "1", make: || value })),
	generator: TryProbe.case_gen,
	test!,
	show: Str.inspect,
}).with_goals(goals)
