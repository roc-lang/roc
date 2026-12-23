app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import SoftFloat
import FloatArith
import OraclePolicy

## Two composed binary32 values; `relation` usually ties `b` to `a` so
## rounding ties, cancellation, subnormals and overflow thresholds recur.
Input := { a : F32, b : F32, relation : U8, k : U8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{ a: Fuzz.f32, b: Fuzz.f32, relation: Fuzz.u8_in(0, 9), k: Fuzz.u8 }.Fuzz
	}
}

format : SoftFloat.Format
format = SoftFloat.single

bits : F32 -> U64
bits = |x| F32.to_bits(x).to_u64()

## Every F32 arithmetic builtin must match the soft-float model bit for bit
## (any NaN matches any NaN), `sqrt` runs only where it does not crash by
## contract, and nothing allocates.
test! : Input => Fuzz.Outcome
test! = |input| {
	a_bits = bits(input.a)
	b_bits = FloatArith.pick_b(format, a_bits, bits(input.b), input.relation, input.k)
	a = F32.from_bits(a_bits.to_u32_wrap())
	b = F32.from_bits(b_bits.to_u32_wrap())
	run_sqrt = !SoftFloat.below_zero(format, a_bits)
	live = Star.live_alloc_count!()
	{ value: o, stats } = Star.measure!(
		"arithmetic",
		|| {
			plus: F32.plus(a, b),
			minus: F32.minus(a, b),
			times: F32.times(a, b),
			div_by: F32.div_by(a, b),
			abs_diff: F32.abs_diff(a, b),
			div_trunc: F32.div_trunc_by(a, b),
			div_floor: F32.div_floor_by(a, b),
			rem: F32.rem_by(a, b),
			negate: F32.negate(a),
			abs: F32.abs(a),
			sqrt: if (run_sqrt) Ok(F32.sqrt(a)) else Err(Skipped),
			sqrt_try: F32.sqrt_try(a),
		},
	)
	if Star.live_alloc_count!() != live {
		crash "F32 arithmetic left a live allocation"
	}
	observed = {
		plus: bits(o.plus),
		minus: bits(o.minus),
		times: bits(o.times),
		div_by: bits(o.div_by),
		abs_diff: bits(o.abs_diff),
		div_trunc: bits(o.div_trunc),
		div_floor: bits(o.div_floor),
		rem: bits(o.rem),
		negate: bits(o.negate),
		abs: bits(o.abs),
		sqrt: match o.sqrt {
			Ok(r) => Ok(bits(r))
			Err(Skipped) => Err(Skipped)
		},
		sqrt_try: match o.sqrt_try {
			Ok(r) => Ok(bits(r))
			Err(SqrtOfNegative) => Err(SqrtOfNegative)
		},
	}
	FloatArith.verify!(format, a_bits, b_bits, observed, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes))
	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: FloatArith.cases(format).map(|named| Fuzz.example({ name: named.name, revision: "1", make: || Input.{ a: F32.from_bits(named.a.to_u32_wrap()), b: F32.from_bits(named.b.to_u32_wrap()), relation: 0, k: 0 } })),
	name: "fdF32Arith",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| Str.inspect({ a: input.a, b: input.b, a_bits: bits(input.a), b_bits: bits(input.b), relation: input.relation, k: input.k }),
}).with_goals(FloatArith.goals(format))
