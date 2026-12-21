app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import Approx
import OraclePolicy

Input := { a_hi : U64, a_lo : U64, a_mode : U8, b_hi : U64, b_lo : U64, b_mode : U8, delta : U64, rel_raw : U64, rel_mode : U8, abs_raw : U64, abs_mode : U8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			a_hi: Fuzz.u64,
			a_lo: Fuzz.u64,
			a_mode: Fuzz.u8_in(0, 5),
			b_hi: Fuzz.u64,
			b_lo: Fuzz.u64,
			b_mode: Fuzz.u8_in(0, 5),
			delta: Fuzz.u64,
			rel_raw: Fuzz.u64,
			rel_mode: Fuzz.u8_in(0, 3),
			abs_raw: Fuzz.u64,
			abs_mode: Fuzz.u8_in(0, 3),
		}.Fuzz
	}
}

attos_from : U64, U64 -> I128
attos_from = |hi, lo| I128.bitwise_or(I128.shl_wrap(U64.to_i128(hi), 64), U64.to_i128(lo))

## Biased toward the extremes, where `abs` and subtraction can overflow.
pick_a : Input -> Dec
pick_a = |input|
	match input.a_mode {
		0 => Dec.lowest
		1 => Dec.highest
		2 => Dec.from_attos(U64.to_i128(input.a_lo))
		3 => Dec.from_attos(0 - U64.to_i128(input.a_lo))
		_ => Dec.from_attos(attos_from(input.a_hi, input.a_lo))
	}

## `b` is usually a small offset from `a`, so pairs land near the tolerance.
pick_b : Input, Dec -> Dec
pick_b = |input, a| {
	offset = Dec.from_attos(U64.to_i128(input.delta))
	match input.b_mode {
		0 => Dec.from_attos(attos_from(input.b_hi, input.b_lo))
		1 => a
		2 => Dec.plus_try(a, offset) ?? a
		3 => Dec.minus_try(a, offset) ?? a
		4 => if (a == Dec.lowest) Dec.highest else Dec.negate(a)
		_ => Dec.lowest
	}
}

lowest_successor : Dec
lowest_successor = Dec.from_attos(I128.lowest + 1)

one_attos : I128
one_attos = 1_000_000_000_000_000_000

## Only valid tolerances are generated (`0 <= rel <= 1`, `abs >= 0`): an
## invalid tolerance crashes by design, and every crash is a finding.
pick_rel : Input -> Dec
pick_rel = |input|
	match input.rel_mode {
		0 => 0.0
		1 => 1.0
		2 => Dec.from_attos(U64.to_i128(input.rel_raw) % (one_attos + 1))
		_ => Dec.from_attos(U64.to_i128(input.rel_raw) % 1_000_000)
	}

pick_abs : Input -> Dec
pick_abs = |input|
	match input.abs_mode {
		0 => 0.0
		1 => Dec.from_attos(U64.to_i128(input.abs_raw))
		2 => Dec.from_attos(I128.shl_wrap(U64.to_i128(input.abs_raw), 63))
		_ => Dec.highest
	}

# Distance is unsigned so even the full span between the endpoints
# fits. Split the magnitude into whole and fractional attos before
# scaling to avoid both Dec multiplication and an overflowing I128 product.
reference : Dec, Dec, Dec, Dec -> Bool
reference = |a, b, rel, abs| {
	left = a.to_attos()
	right = b.to_attos()
	distance = I128.abs_diff(left, right)
	largest = U128.max(I128.abs_diff(left, 0), I128.abs_diff(right, 0))
	# |Dec.lowest| exceeds the largest representable tolerance by one atto.
	magnitude = U128.min(largest, I128.highest.to_u128_wrap())
	scale = one_attos.to_u128_wrap()
	rate = rel.to_attos().to_u128_wrap()
	whole = magnitude.div_trunc_by(scale) * rate
	fraction = ((magnitude % scale) * rate).div_trunc_by(scale)
	distance <= abs.to_attos().to_u128_wrap() or distance <= whole + fraction
}

sample : Dec, Dec, Dec, Dec -> Input
sample = |a, b, rel, abs| Input.{
	a_hi: a.to_attos().shr_wrap(64).to_u64_wrap(),
	a_lo: a.to_attos().to_u64_wrap(),
	a_mode: 5,
	b_hi: b.to_attos().shr_wrap(64).to_u64_wrap(),
	b_lo: b.to_attos().to_u64_wrap(),
	b_mode: 0,
	delta: 0,
	rel_raw: rel.to_attos().to_u64_wrap(),
	rel_mode: 2,
	abs_raw: abs.to_attos().to_u64_wrap(),
	abs_mode: if (abs == Dec.highest) 3 else 1,
}

## `Dec.is_approx_eq` must never crash on valid tolerances (including at
## `Dec.lowest`/`Dec.highest`), match the reference, be symmetric, reflexive
## and monotonic, reduce to `==` with zero tolerances, and never allocate.
test! : Input => Fuzz.Outcome
test! = |input| {
	if input.a_mode > 5 or input.b_mode > 5 or input.rel_mode > 3 or input.abs_mode > 3 {
		return Fuzz.reject
	}
	a = pick_a(input)
	b = pick_b(input, a)
	rel = pick_rel(input)
	abs = pick_abs(input)
	tol = { rel, abs }

	# Comparing scalar operands requires zero allocations and thus zero bytes.
	{ value: result, stats } = Star.measure!("is_approx_eq", || Dec.is_approx_eq(a, b, tol))
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "unexpected allocation in Dec.is_approx_eq"
	}

	expected = reference(a, b, rel, abs)
	verdict = Approx.check(expected, result)
	if verdict != Correct {
		crash "Dec.is_approx_eq ${Str.inspect(verdict)} for ${Str.inspect({ a, b, tol })}"
	}
	if a == 8 and b == 6 and rel == 0.25 and abs == 0 {
		Star.mark!("relative boundary")
		Approx.mutant!("mutant:scale-by-smaller", expected, False, FalseNegative)
	}
	if a == -3 and b == 1 and rel == 0 and abs == 4 {
		Star.mark!("absolute boundary")
		Approx.mutant!("mutant:strict-bound", expected, False, FalseNegative)
	}
	if a == 8 and b == 5 and rel == 0.25 and abs == 1 {
		Star.mark!("outside both")
		Approx.mutant!("mutant:add-bounds", expected, True, FalsePositive)
	}
	if a == 8 and b == 5 and rel == 0.25 and abs == 3 {
		Star.mark!("absolute dominates")
		Approx.mutant!("mutant:ignore-abs-when-rel", expected, False, FalseNegative)
	}
	# |Dec.lowest| does not fit in a Dec, but its magnitude still scales rel.
	if a == Dec.lowest and b == lowest_successor and rel == 0.000000000000000001 and abs == 0 {
		Star.mark!("lowest relative")
		Approx.mutant!("mutant:lowest-magnitude-zero", expected, False, FalseNegative)
	}
	if a == Dec.lowest and b == 0 and rel == 0 and abs == 0 and !result {
		Star.mark!("lowest vs zero")
	}
	if a == Dec.lowest and b == Dec.highest and abs == Dec.highest and rel == 1 {
		Star.mark!("full span")
		Approx.mutant!("mutant:wrapping-distance", expected, True, FalsePositive)
	}
	if a == Dec.lowest and b == -0.000000000000000001 and abs == Dec.highest and result {
		Star.mark!("largest distance")
	}
	if a == Dec.lowest and b == Dec.lowest and result {
		Star.mark!("lowest equal")
	}
	if a == 0.000000000000000003 and b == 0.000000000000000001 and rel == 0.5 and abs == 0 {
		Star.mark!("fractional atto")
		Approx.mutant!("mutant:round-scaled-bound", expected, True, FalsePositive)
	}

	if result != Dec.is_approx_eq(b, a, tol) {
		crash "Dec.is_approx_eq was not symmetric"
	}

	if !Dec.is_approx_eq(a, a, tol) {
		crash "Dec.is_approx_eq was not reflexive"
	}

	looser = { rel: Dec.min(1.0, rel * 2.0), abs: Dec.plus_try(abs, abs) ?? abs }
	if result and !Dec.is_approx_eq(a, b, looser) {
		crash "Dec.is_approx_eq was not monotonic in its tolerances"
	}

	if Dec.is_approx_eq(a, b, { rel: 0.0, abs: 0.0 }) != (a == b) {
		crash "Dec.is_approx_eq with zero tolerances differed from =="
	}

	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "lowest-vs-zero", revision: "1", make: || sample(Dec.lowest, 0, 0, 0) }),
		Fuzz.example({ name: "full-span", revision: "1", make: || sample(Dec.lowest, Dec.highest, 1, Dec.highest) }),
		Fuzz.example({ name: "largest-distance", revision: "1", make: || sample(Dec.lowest, -0.000000000000000001, 0, Dec.highest) }),
		Fuzz.example({ name: "lowest-equal", revision: "1", make: || sample(Dec.lowest, Dec.lowest, 0, 0) }),
		Fuzz.example({ name: "fractional-atto", revision: "1", make: || sample(0.000000000000000003, 0.000000000000000001, 0.5, 0) }),
		Fuzz.example({ name: "relative-boundary", revision: "1", make: || sample(8, 6, 0.25, 0) }),
		Fuzz.example({ name: "absolute-boundary", revision: "1", make: || sample(-3, 1, 0, 4) }),
		Fuzz.example({ name: "outside-both", revision: "1", make: || sample(8, 5, 0.25, 1) }),
		Fuzz.example({ name: "absolute-dominates", revision: "1", make: || sample(8, 5, 0.25, 3) }),
		Fuzz.example({ name: "lowest-relative", revision: "1", make: || sample(Dec.lowest, lowest_successor, 0.000000000000000001, 0) }),
	],
	name: "decIsApproxEq",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: Str.inspect,
}).with_goals([
	"lowest vs zero",
	"full span",
	"largest distance",
	"lowest equal",
	"fractional atto",
	"mutant:wrapping-distance",
	"mutant:round-scaled-bound",
	"relative boundary",
	"absolute boundary",
	"outside both",
	"mutant:scale-by-smaller",
	"mutant:strict-bound",
	"mutant:add-bounds",
	"absolute dominates",
	"mutant:ignore-abs-when-rel",
	"lowest relative",
	"mutant:lowest-magnitude-zero",
])
