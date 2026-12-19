app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TryProbe

## Try.to_hash observed through keys whose equality always holds: a set
## holding one key finds another exactly when their hashes agree (and a
## lookup with a different hash fails except for rare bucket and
## fingerprint coincidences, which the collision counts tolerate).
##
## For every salt, Try.to_hash must agree with the documented composition
## (the variant index written as a U64, then the payload's own hash), must
## not depend on how an equal payload is stored (exact, spare capacity or a
## slice of a longer buffer), and must separate Ok from Err and different
## payloads for almost every salt. Hashing inside a lookup allocates and
## releases nothing and leaves aliased payloads untouched.
Case : { ok : Bool, spec : List(U8), other : List(U8), base : U64 }

case_gen : Fuzz.Generator(Case)
case_gen = {
	ok: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	spec: TryProbe.spec_gen,
	other: TryProbe.spec_gen,
	base: Fuzz.u64,
}.Fuzz

## Mode 0 hashes with the function under test, mode 1 with the documented
## composition, mode 2 is a defective hash without the variant index and
## mode 3 a defective hash that ignores the payload.
compose : U8, Try(ok, err), Hasher -> Hasher
	where [ok.to_hash : ok, Hasher -> Hasher, err.to_hash : err, Hasher -> Hasher]
compose = |mode, value, h|
	match mode {
		0 => Try.to_hash(value, h)
		1 =>
			match value {
				Ok(x) => x.to_hash(Hasher.write_u64(h, 0))
				Err(e) => e.to_hash(Hasher.write_u64(h, 1))
			}
		2 =>
			match value {
				Ok(x) => x.to_hash(h)
				Err(e) => e.to_hash(h)
			}
		_ =>
			match value {
				Ok(_) => Hasher.write_u64(h, 0)
				Err(_) => Hasher.write_u64(h, 1)
			}
	}

Flat := { mode : U8, salt : U64, value : Try(Str, Str) }.{
	is_eq : Flat, Flat -> Bool
	is_eq = |_, _| Bool.True

	to_hash : Flat, Hasher -> Hasher
	to_hash = |k, h| compose(k.mode, k.value, Hasher.write_u64(h, k.salt))
}

Deep := { mode : U8, salt : U64, value : Try(List(List(Str)), Try(List(Str), Str)) }.{
	is_eq : Deep, Deep -> Bool
	is_eq = |_, _| Bool.True

	to_hash : Deep, Hasher -> Hasher
	to_hash = |k, h| compose(k.mode, k.value, Hasher.write_u64(h, k.salt))
}

salts : Case -> List(U64)
salts = |c| List.repeat(0.U64, 64).map_with_index(|_, i| c.base.plus_wrap(i * 7919))

flat_agree : U8, U8, U64, Try(Str, Str), Try(Str, Str) -> Bool
flat_agree = |ma, mb, salt, x, y| Set.single(Flat.{ mode: ma, salt, value: x }).contains(Flat.{ mode: mb, salt, value: y })

deep_agree : U8, U8, U64, Try(List(List(Str)), Try(List(Str), Str)), Try(List(List(Str)), Try(List(Str), Str)) -> Bool
deep_agree = |ma, mb, salt, x, y| Set.single(Deep.{ mode: ma, salt, value: x }).contains(Deep.{ mode: mb, salt, value: y })

text : List(U8) -> Str
text = |spec| (TryProbe.text.make)(spec)

## The same text in a buffer with spare capacity.
roomy : List(U8) -> Str
roomy = |spec| Str.with_capacity(64).concat(text(spec))

## The same text as the tail of a longer string.
sliced : List(U8) -> Str
sliced = |spec| "#".repeat(30).concat(text(spec)).drop_prefix("#".repeat(30))

deep : Bool, List(U8), (List(U8) -> Str) -> Try(List(List(Str)), Try(List(Str), Str))
deep = |ok, spec, build|
	if ok {
		Ok(TryProbe.chunks(spec).map(|c| c.map(TryProbe.word)).append([build(spec)]))
	} else if spec.len() % 2 == 0 {
		Err(Ok(spec.map(TryProbe.word).append(build(spec))))
	} else {
		Err(Err(build(spec)))
	}

flat : Bool, Str -> Try(Str, Str)
flat = |ok, s| if (ok) Ok(s) else Err(s)

check! : Case => {}
check! = |c| {
	exact = flat(c.ok, text(c.spec))
	spare = flat(c.ok, roomy(c.spec))
	slice = flat(c.ok, sliced(c.spec))
	exact_deep = deep(c.ok, c.spec, text)
	slice_deep = deep(c.ok, c.spec, sliced)
	for salt in salts(c) {
		if !flat_agree(0, 1, salt, exact, exact) or !deep_agree(0, 1, salt, exact_deep, exact_deep) {
			crash "Try.to_hash disagreed with the variant index followed by the payload hash"
		}
		if !flat_agree(0, 0, salt, exact, spare) or !flat_agree(0, 0, salt, exact, slice) or !deep_agree(0, 0, salt, exact_deep, slice_deep) {
			crash "Try.to_hash depended on how an equal payload is stored"
		}
	}
	Star.mark!("storage")
	# Ok and Err of the same text, and two different texts.
	s = text(c.spec)
	t = text(c.spec).concat(text(c.other)).concat("|")
	variants = |mode| salts(c).count_if(|salt| flat_agree(mode, mode, salt, Ok(s), Err(s)))
	payloads = |mode| salts(c).count_if(|salt| flat_agree(mode, mode, salt, flat(c.ok, s), flat(c.ok, t)))
	if variants(0) > 16 {
		crash "Try.to_hash gave Ok and Err of the same payload the same hash for ${variants(0).to_str()} of 64 salts"
	}
	if payloads(0) > 16 {
		crash "Try.to_hash gave different payloads the same hash for ${payloads(0).to_str()} of 64 salts"
	}
	if variants(2) <= 16 {
		crash "a hash without the variant index went undetected"
	}
	Star.mark!("mutant:no variant index")
	if payloads(3) <= 16 {
		crash "a hash that ignores the payload went undetected"
	}
	Star.mark!("mutant:payload ignored")
	if salts(c).all(|salt| flat_agree(2, 1, salt, exact, exact)) {
		crash "a hash without the variant index matched the documented composition"
	}
	Star.mark!("mutant:undocumented composition")
	# A lookup that hashes an aliased heap payload allocates nothing,
	# releases nothing and leaves the alias intact.
	TryProbe.balanced!(
		"lookup",
		|| {
			payload = TryProbe.fence!(deep(c.ok, c.spec, text))
			alias = payload
			set = TryProbe.fence!(Set.single(Deep.{ mode: 0, salt: c.base, value: deep(c.ok, c.spec, text) }))
			probe = Deep.{ mode: 0, salt: c.base, value: payload }
			before = Star.live_alloc_count!()
			found = Star.measure!("to_hash", || set.contains(probe))
			after = Star.live_alloc_count!()
			TryProbe.expect!("to_hash", found.value, { before, after, stats: found.stats }, 0, 0)
			# The set and the probe stay alive past the statement, so nothing may be released.
			if !set.contains(probe) {
				crash "the lookup set lost its key"
			}
			if alias != deep(c.ok, c.spec, text) {
				crash "hashing changed an aliased payload"
			}
			Star.mark!("shared")
		},
	)
	if c.ok {
		Star.mark!("Ok")
	} else if c.spec.len() % 2 == 0 {
		Star.mark!("Err(Ok)")
	} else {
		Star.mark!("Err(Err)")
	}
	if c.spec.any(|b| b % 40 > 23) {
		Star.mark!("heap payload")
	}
}

test! : Case => Fuzz.Outcome
test! = |c| {
	if c.spec.len() > 5 or c.other.len() > 5 {
		return Fuzz.reject
	}
	check!(c)
	# The case stays owned here until every check is done, so no check's
	# baseline sees its blocks released by an early last use.
	kept = TryProbe.fence!(c)
	if kept.spec.len() > 5 or kept.other.len() > 5 {
		crash "the case grew while the check borrowed it"
	}
	Fuzz.keep
}

cases : List((Str, Case))
cases = [
	("empty ok", { ok: Bool.True, spec: [], other: [], base: 0 }),
	("empty err", { ok: Bool.False, spec: [], other: [1], base: 18446744073709551615 }),
	("inline ok", { ok: Bool.True, spec: [3, 5], other: [5, 3], base: 77 }),
	("heap err nested", { ok: Bool.False, spec: [30, 31, 1], other: [], base: 12345 }),
	("heap err flat", { ok: Bool.False, spec: [24, 39], other: [24], base: 1 }),
	("heap ok", { ok: Bool.True, spec: [39, 0, 24, 2, 25], other: [], base: 9 }),
]

property = Fuzz.target_with!({
	name: "elemsTryHash",
	examples: cases.map(|(name, value)| Fuzz.example({ name, revision: "1", make: || value })),
	generator: case_gen,
	test!,
	show: Str.inspect,
}).with_goals(["storage", "to_hash", "shared", "Ok", "Err(Ok)", "Err(Err)", "heap payload", "mutant:no variant index", "mutant:payload ignored", "mutant:undocumented composition", "mutant:extra call", "mutant:double release"])

target = Star.suite([
	property,
	Bench.workload({
		name: "Try.to_hash on Try(List(Str), Str)",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| {
			v : Try(List(Str), Str)
			v = Ok(List.repeat("payload-string-beyond-inline", n))
			v
		},
		run: |v| Set.empty().insert(v).len(),
		max_growth: Linear,
	}),
])
