app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import Approx
import OraclePolicy

Input := { a : F64, b_raw : F64, b_mode : U8, ulps : U8, rel_raw : U64, rel_mode : U8, abs_raw : F64, abs_mode : U8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			a: Fuzz.f64,
			b_raw: Fuzz.f64,
			b_mode: Fuzz.u8_in(0, 5),
			ulps: Fuzz.u8_in(0, 8),
			rel_raw: Fuzz.u64,
			rel_mode: Fuzz.u8_in(0, 3),
			abs_raw: Fuzz.f64,
			abs_mode: Fuzz.u8_in(0, 3),
		}.Fuzz
	}
}

## Derive `b` from `a` most of the time, so the fuzzer spends its effort near
## the tolerance boundary instead of on unrelated pairs that are never close.
pick_b : Input -> F64
pick_b = |input|
	match input.b_mode {
		0 => input.b_raw
		1 => input.a
		2 => F64.negate(input.a)
		3 => F64.from_bits(U64.plus_wrap(F64.to_bits(input.a), U8.to_u64(input.ulps)))
		4 => F64.from_bits(U64.minus_wrap(F64.to_bits(input.a), U8.to_u64(input.ulps)))
		_ => input.a + input.b_raw * 1e-9
	}

## Only valid tolerances are generated (`0 <= rel <= 1`, `abs` finite and
## non-negative): an invalid tolerance crashes by design, and every crash is a
## finding.
pick_rel : Input -> F64
pick_rel = |input| {
	fraction = F64.min(1.0, U64.to_f64(input.rel_raw) / U64.to_f64(U64.highest))
	match input.rel_mode {
		0 => 0.0
		1 => 1.0
		2 => fraction
		_ => fraction * fraction * fraction * 1e-6
	}
}

pick_abs : Input -> F64
pick_abs = |input| {
	magnitude = if (F64.is_finite(input.abs_raw)) F64.abs(input.abs_raw) else 0.0
	match input.abs_mode {
		0 => 0.0
		1 => magnitude
		2 => 1e-12
		_ => magnitude * 1e-30
	}
}

# Classify by exponent and significand bits, independently of is_finite,
# is_float_eq and abs. Encoded positive magnitudes are in numeric order.
# Keep arithmetic in the input width to match IEEE rounding at the boundary.
reference : F64, F64, F64, F64 -> Bool
reference = |a, b, rel, abs| {
	left = a.to_bits().bitwise_and(0x7fffffffffffffff)
	right = b.to_bits().bitwise_and(0x7fffffffffffffff)
	largest = U64.max(left, right)
	if largest >= 0x7ff0000000000000 {
		largest == 0x7ff0000000000000 and a.to_bits() == b.to_bits()
	} else {
		distance = if (a >= b) a - b else b - a
		distance <= abs or distance <= rel * F64.from_bits(largest)
	}
}

sample : F64, F64, U64, F64 -> Input
sample = |a, b, rel, abs| Input.{
	a,
	b_raw: b,
	b_mode: 0,
	ulps: 0,
	rel_raw: rel,
	rel_mode: 2,
	abs_raw: abs,
	abs_mode: 1,
}

## `F64.is_approx_eq` must match the reference definition, be symmetric,
## reject NaN, be reflexive for every non-NaN value, be monotonic in both
## tolerances, reduce to `is_float_eq` with zero tolerances, and never
## allocate.
test! : Input => Fuzz.Outcome
test! = |input| {
	if input.b_mode > 5 or input.ulps > 8 or input.rel_mode > 3 or input.abs_mode > 3 {
		return Fuzz.reject
	}
	a = input.a
	b = pick_b(input)
	rel = pick_rel(input)
	abs = pick_abs(input)
	tol = { rel, abs }

	# Comparing scalar operands requires zero allocations and thus zero bytes.
	{ value: result, stats } = Star.measure!("is_approx_eq", || F64.is_approx_eq(a, b, tol))
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "unexpected allocation in F64.is_approx_eq"
	}

	expected = reference(a, b, rel, abs)
	verdict = Approx.check(expected, result)
	if verdict != Correct {
		crash "F64.is_approx_eq ${Str.inspect(verdict)} for ${Str.inspect({ a, b, tol })}"
	}
	if a.to_bits() == 0 and b.to_bits() == 0 and rel == 0 and abs == 0 and result {
		Star.mark!("positive zeros")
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
	if a.to_bits() == 0x8000000000000000 and b.to_bits() == 0 and rel == 0 and abs == 0 {
		Star.mark!("signed zeros")
		Approx.mutant!("mutant:bitwise-equality", expected, False, FalseNegative)
	}
	if a.is_nan() and b.is_nan() {
		Star.mark!("NaN pair")
		Approx.mutant!("mutant:equal-NaNs", expected, True, FalsePositive)
	}
	if a.is_infinite() and b.is_infinite() {
		if a.to_bits() == b.to_bits() and result {
			Star.mark!("same infinity")
		}
		if a.to_bits() != b.to_bits() and rel == 1 {
			Star.mark!("opposite infinities")
			Approx.mutant!("mutant:unbounded-infinity", expected, True, FalsePositive)
		}
	}
	if a.to_bits() == 1 and b.to_bits() == 0 and rel == 0 and abs == 0 {
		Star.mark!("least subnormal")
		Approx.mutant!("mutant:flush-to-zero", expected, True, FalsePositive)
	}
	if a == F64.highest and b == F64.lowest and abs == F64.highest and !result {
		Star.mark!("infinite difference")
	}

	if result != F64.is_approx_eq(b, a, tol) {
		crash "F64.is_approx_eq was not symmetric"
	}

	if (F64.is_nan(a) or F64.is_nan(b)) and result {
		crash "F64.is_approx_eq accepted NaN"
	}

	if !F64.is_nan(a) and !F64.is_approx_eq(a, a, tol) {
		crash "F64.is_approx_eq was not reflexive"
	}

	doubled_abs = if (F64.is_finite(abs * 2.0)) abs * 2.0 else abs
	looser = { rel: F64.min(1.0, rel * 2.0), abs: doubled_abs }
	if result and !F64.is_approx_eq(a, b, looser) {
		crash "F64.is_approx_eq was not monotonic in its tolerances"
	}

	if F64.is_approx_eq(a, b, { rel: 0.0, abs: 0.0 }) != F64.is_float_eq(a, b) {
		crash "F64.is_approx_eq with zero tolerances differed from is_float_eq"
	}

	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "positive-zeros", revision: "1", make: || sample(0, 0, 0, 0) }),
		Fuzz.example({ name: "signed-zeros", revision: "1", make: || sample(F64.from_bits(0x8000000000000000), 0, 0, 0) }),
		Fuzz.example({ name: "nan-pair", revision: "1", make: || sample(F64.nan, F64.nan, U64.highest, 1) }),
		Fuzz.example({ name: "same-infinity", revision: "1", make: || sample(F64.infinity, F64.infinity, 0, 0) }),
		Fuzz.example({ name: "opposite-infinities", revision: "1", make: || sample(F64.infinity, -F64.infinity, U64.highest, 0) }),
		Fuzz.example({ name: "least-subnormal", revision: "1", make: || sample(F64.from_bits(1), 0, 0, 0) }),
		Fuzz.example({ name: "overflowing-difference", revision: "1", make: || sample(F64.highest, F64.lowest, U64.highest, F64.highest) }),
		Fuzz.example({ name: "relative-boundary", revision: "1", make: || sample(8, 6, 0x4000000000000000, 0) }),
		Fuzz.example({ name: "absolute-boundary", revision: "1", make: || sample(-3, 1, 0, 4) }),
		Fuzz.example({ name: "outside-both", revision: "1", make: || sample(8, 5, 0x4000000000000000, 1) }),
		Fuzz.example({ name: "absolute-dominates", revision: "1", make: || sample(8, 5, 0x4000000000000000, 3) }),
	],
	name: "f64IsApproxEq",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: Str.inspect,
}).with_goals([
	"positive zeros",
	"signed zeros",
	"NaN pair",
	"same infinity",
	"opposite infinities",
	"least subnormal",
	"infinite difference",
	"mutant:bitwise-equality",
	"mutant:equal-NaNs",
	"mutant:unbounded-infinity",
	"mutant:flush-to-zero",
	"relative boundary",
	"absolute boundary",
	"outside both",
	"mutant:scale-by-smaller",
	"mutant:strict-bound",
	"mutant:add-bounds",
	"absolute dominates",
	"mutant:ignore-abs-when-rel",
])
