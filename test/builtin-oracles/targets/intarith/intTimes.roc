app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import IntModel

## Multiplication and exponentiation for all ten integer types: `times`,
## `times_wrap`, `times_overflows`, `times_try`, `times_saturated`, `pow`
## and `pow_try`. The reference multiplies exactly (an I128 or U128 for
## widths up to 64 bits; a 256-bit schoolbook product of two-limb
## magnitudes for U128 and I128) and raises to a power by repeated exact
## multiplication. Every operation must allocate nothing.
##
## `times` and `pow` are called directly where the reference says the result
## fits, and verified to crash in an isolated child process via
## `Star.expect_crash!` where it overflows or underflows; `times_try`,
## `times_saturated` and `pow_try` also pin those inputs.
Input : { a : IntModel.Pick, b : IntModel.Pick, exponent : IntModel.Pick }

## What every multiplicative operation returned at one width.
Products(t) : {
	times : Try(t, [NotCalled]),
	times_wrap : t,
	times_overflows : Bool,
	times_try : Try(t, [Overflow]),
	times_saturated : t,
	pow : Try(t, [NotCalled]),
	pow_try : IntModel.Power(t),
}

expected_power : IntModel.Width(t, u, m), IntModel.Power(m) -> IntModel.Power(t)
expected_power = |w, p| match p {
	Value(v) => Value((w.of)(v))
	Overflow => Overflow
	Underflow => Underflow
}

judge : IntModel.Width(t, u, m), m, m, m, Products(t) -> List(Str)
	where [t.is_eq : t, t -> Bool]
judge = |w, am, bm, em, got| {
	model = w.model
	product = (model.mul)(am, bm)
	saturated = if product.fits {
		(w.of)(product.value)
	} else if product.above {
		(w.of)(model.highest)
	} else {
		(w.of)(model.lowest)
	}
	power = expected_power(w, (model.pow)(am, em))
	[
		("times", got.times == (if (product.fits) Ok((w.of)(product.value)) else Err(NotCalled))),
		("times_wrap", got.times_wrap == (w.of)(product.value)),
		("times_overflows", got.times_overflows == !product.fits),
		("times_try", got.times_try == (if (product.fits) Ok((w.of)(product.value)) else Err(Overflow))),
		("times_saturated", got.times_saturated == saturated),
		(
			"pow",
			got.pow == (
				match power {
					Value(v) => Ok(v)
					_ => Err(NotCalled)
				}
			),
		),
		("pow_try", got.pow_try == power),
	].keep_if(|(_, ok)| !ok).map(|(label, _)| label)
}

witness! : List(Str), Str, Str => {}
witness! = |problems, clause, label| {
	if !problems.contains(clause) {
		crash "${label} was not detected by the ${clause} check"
	}
	Star.mark!(label)
}

## Shared by both signednesses once `pow_try` is reduced to `Power(t)`.
check_with! : IntModel.Width(t, u, m), Input, (t, t => IntModel.Power(t)) => {}
	where [
		t.times : t, t -> t,
		t.times_wrap : t, t -> t,
		t.times_overflows : t, t -> Bool,
		t.times_try : t, t -> Try(t, [Overflow]),
		t.times_saturated : t, t -> t,
		t.pow : t, t -> t,
		t.is_eq : t, t -> Bool,
	]
check_with! = |w, input, pow_try!| {
	model = w.model
	name = model.name
	am = (model.pick)(input.a)
	bm = (model.pick)(input.b)
	em = (model.pick)(input.exponent)
	a = (w.of)(am)
	b = (w.of)(bm)
	e = (w.of)(em)
	product = (model.mul)(am, bm)
	power = (model.pow)(am, em)
	got = {
		times: if (product.fits) Ok(IntModel.none!("times", || a.times(b))) else Err(NotCalled),
		times_wrap: IntModel.none!("times_wrap", || a.times_wrap(b)),
		times_overflows: IntModel.none!("times_overflows", || a.times_overflows(b)),
		times_try: IntModel.none!("times_try", || a.times_try(b)),
		times_saturated: IntModel.none!("times_saturated", || a.times_saturated(b)),
		pow: match power {
			Value(_) => Ok(IntModel.none!("pow", || a.pow(e)))
			_ => Err(NotCalled)
		},
		pow_try: pow_try!(a, e),
	}
	problems = judge(w, am, bm, em, got)
	if !problems.is_empty() {
		crash "${name} ${(model.show)(am)}, ${(model.show)(bm)}, exponent ${(model.show)(em)}: wrong ${Str.inspect(problems)} in ${Str.inspect(got)}"
	}

	if !product.fits {
		Star.expect_crash!("${name} times overflow", || a.times(b))
		Star.mark!("${name} times overflows ${if (product.above) "above" else "below"}")
		if !got.times_wrap.is_eq(got.times_saturated) {
			witness!(judge(w, am, bm, em, { ..got, times_saturated: got.times_wrap }), "times_saturated", "mutant:product saturates by wrapping")
		}
		witness!(judge(w, am, bm, em, { ..got, times_try: Ok(got.times_wrap) }), "times_try", "mutant:times_try ignores overflow")
		wrong_way = if (product.above) model.lowest else model.highest
		witness!(judge(w, am, bm, em, { ..got, times_saturated: (w.of)(wrong_way) }), "times_saturated", "mutant:product saturates toward the wrong bound")
	} else if (model.same)(product.value, model.highest) {
		Star.mark!("${name} times reaches highest")
	} else if model.signed and (model.same)(product.value, model.lowest) {
		Star.mark!("${name} times reaches lowest")
		witness!(judge(w, am, bm, em, { ..got, times_overflows: Bool.True }), "times_overflows", "mutant:product overflows at lowest")
	}
	witness!(judge(w, am, bm, em, { ..got, times_overflows: !got.times_overflows }), "times_overflows", "mutant:product overflow flag inverted")

	match power {
		Value(v) => {
			exponent_is_large = (model.compare)(em, model.one) == Greater
			base_is_large = (model.compare)((model.abs_diff)(am, model.zero), model.one) == Greater
			if exponent_is_large and base_is_large {
				Star.mark!("${name} pow fits")
				# Square-and-multiply that drops the final multiplication.
				smaller = (model.pow)(am, (model.sub)(em, model.one).value)
				witness!(judge(w, am, bm, em, { ..got, pow_try: expected_power(w, smaller) }), "pow_try", "mutant:pow one multiplication short")
			}
			if (model.same)(v, model.lowest) and model.signed and base_is_large {
				Star.mark!("${name} pow reaches lowest")
				witness!(judge(w, am, bm, em, { ..got, pow_try: Overflow }), "pow_try", "mutant:pow overflows at lowest")
			}
			if (model.same)(v, model.highest) {
				Star.mark!("${name} pow reaches highest")
				witness!(judge(w, am, bm, em, { ..got, pow_try: Overflow }), "pow_try", "mutant:pow overflows at highest")
			}
			if (model.same)(am, model.zero) and (model.same)(em, model.zero) {
				Star.mark!("zero to the zero")
				witness!(judge(w, am, bm, em, { ..got, pow_try: Value((w.of)(model.zero)) }), "pow_try", "mutant:zero to the zero is zero")
			}
			if model.signed and (model.sign)(em) == Negative {
				Star.mark!("${name} pow of a unit to a negative exponent")
				# Losing the parity of a negative exponent of minus one.
				flipped = if ((model.same)(v, model.one)) (model.sub)(model.zero, model.one).value else model.one
				if !(model.same)(am, model.one) {
					witness!(judge(w, am, bm, em, { ..got, pow_try: Value((w.of)(flipped)) }), "pow_try", "mutant:negative exponent parity lost")
				}
			}
		}
		Overflow => {
			Star.expect_crash!("${name} pow overflow", || a.pow(e))
			Star.mark!("${name} pow overflows")
			witness!(judge(w, am, bm, em, { ..got, pow_try: Value(got.times_wrap) }), "pow_try", "mutant:pow overflow reported as a value")
		}
		Underflow => {
			Star.expect_crash!("${name} pow underflow", || a.pow(e))
			Star.mark!("${name} pow underflows")
			witness!(judge(w, am, bm, em, { ..got, pow_try: Overflow }), "pow_try", "mutant:pow underflow reported as overflow")
		}
	}
}

check_unsigned! : IntModel.Width(t, u, m), Input => {}
	where [
		t.times : t, t -> t,
		t.times_wrap : t, t -> t,
		t.times_overflows : t, t -> Bool,
		t.times_try : t, t -> Try(t, [Overflow]),
		t.times_saturated : t, t -> t,
		t.pow : t, t -> t,
		t.pow_try : t, t -> Try(t, [Overflow]),
		t.is_eq : t, t -> Bool,
	]
check_unsigned! = |w, input|
	check_with!(
		w,
		input,
		|a, e|
			match IntModel.none!("pow_try", || a.pow_try(e)) {
				Ok(v) => Value(v)
				Err(Overflow) => Overflow
			},
	)

check_signed! : IntModel.Width(t, u, m), Input => {}
	where [
		t.times : t, t -> t,
		t.times_wrap : t, t -> t,
		t.times_overflows : t, t -> Bool,
		t.times_try : t, t -> Try(t, [Overflow]),
		t.times_saturated : t, t -> t,
		t.pow : t, t -> t,
		t.pow_try : t, t -> Try(t, [Overflow, Underflow]),
		t.is_eq : t, t -> Bool,
	]
check_signed! = |w, input|
	check_with!(
		w,
		input,
		|a, e|
			match IntModel.none!("pow_try", || a.pow_try(e)) {
				Ok(v) => Value(v)
				Err(Overflow) => Overflow
				Err(Underflow) => Underflow
			},
	)

test! : Input => Fuzz.Outcome
test! = |input| {
	check_unsigned!(IntModel.u8, input)
	check_signed!(IntModel.i8, input)
	check_unsigned!(IntModel.u16, input)
	check_signed!(IntModel.i16, input)
	check_unsigned!(IntModel.u32, input)
	check_signed!(IntModel.i32, input)
	check_unsigned!(IntModel.u64, input)
	check_signed!(IntModel.i64, input)
	check_unsigned!(IntModel.u128, input)
	check_signed!(IntModel.i128, input)
	Fuzz.keep
}

## Exponents are mostly small (-4 to 127), so results near every width's
## edge are common, and sometimes any operand.
exponent : Fuzz.Generator(IntModel.Pick)
exponent = Fuzz.map2(
	Fuzz.u8_in(0, 3),
	IntModel.pick,
	|mode, p| if (mode == 0) p else IntModel.small_pick((p.lo % 132).to_i64_wrap() - 4),
)

example : Str, IntModel.Pick, IntModel.Pick, IntModel.Pick -> Fuzz.Example(Input)
example = |name, a, b, e| Fuzz.example({ name, revision: "1", make: || { a, b, exponent: e } })

two : IntModel.Pick
two = IntModel.small_pick(2)

goals : List(Str)
goals =
	IntModel.names.join_map(|n| ["${n} times overflows above", "${n} times reaches highest", "${n} pow fits", "${n} pow overflows", "${n} pow reaches highest"])
		.concat(IntModel.signed_names.join_map(|n| ["${n} times overflows below", "${n} times reaches lowest", "${n} pow reaches lowest", "${n} pow underflows", "${n} pow of a unit to a negative exponent"]))
		.concat([
			"zero to the zero",
			"mutant:product saturates by wrapping",
			"mutant:times_try ignores overflow",
			"mutant:product saturates toward the wrong bound",
			"mutant:product overflows at lowest",
			"mutant:product overflow flag inverted",
			"mutant:pow one multiplication short",
			"mutant:pow overflows at lowest",
			"mutant:zero to the zero is zero",
			"mutant:negative exponent parity lost",
			"mutant:pow overflow reported as a value",
			"mutant:pow underflow reported as overflow",
			"mutant:pow overflows at highest",
		])

property = Fuzz.target_with!({
	examples: [
		example("highest times two", IntModel.highest_pick, two, IntModel.width_pick(1)),
		example("highest times one", IntModel.highest_pick, IntModel.one_pick, IntModel.width_pick(0)),
		example("lowest times minus one", IntModel.lowest_pick, IntModel.minus_one_pick, IntModel.zero_pick),
		example("lowest times one", IntModel.lowest_pick, IntModel.one_pick, IntModel.one_pick),
		example("top bit times two", IntModel.power_pick(127, 0), two, IntModel.small_pick(-3)),
		example("quarter times minus two", IntModel.power_pick(126, 0), IntModel.small_pick(-2), IntModel.width_pick(1)),
		example("quarter times two", IntModel.power_pick(126, 0), two, IntModel.width_pick(2)),
		example("limb straddle", IntModel.power_pick(64, -1), IntModel.power_pick(64, -1), IntModel.small_pick(2)),
		example("cross limb", IntModel.raw_pick(0, 0xffffffffffffffff), IntModel.raw_pick(1, 1), IntModel.small_pick(64)),
		example("minus two to the top bit", IntModel.small_pick(-2), IntModel.small_pick(-2), IntModel.width_pick(1)),
		example("two to the top bit", two, two, IntModel.width_pick(1)),
		example("two to the width", two, IntModel.highest_pick, IntModel.width_pick(0)),
		example("minus one to minus three", IntModel.minus_one_pick, IntModel.lowest_pick, IntModel.small_pick(-3)),
		example("minus one to minus four", IntModel.minus_one_pick, IntModel.highest_pick, IntModel.small_pick(-4)),
		example("zero to the zero", IntModel.zero_pick, IntModel.zero_pick, IntModel.zero_pick),
		example("zero to minus one", IntModel.zero_pick, IntModel.minus_one_pick, IntModel.minus_one_pick),
		example("two to minus one", two, IntModel.small_pick(3), IntModel.minus_one_pick),
		example("highest to the first", IntModel.highest_pick, IntModel.one_pick, IntModel.one_pick),
		example("highest squared", IntModel.highest_pick, IntModel.highest_pick, two),
		example("random", IntModel.raw_pick(0x9e3779b97f4a7c15, 0xbf58476d1ce4e5b9), IntModel.masked_pick(70, 0x94d049bb133111eb, 0x2545f4914f6cdd1d), IntModel.small_pick(3)),
	],
	name: "intTimes",
	generator: { a: IntModel.pick, b: IntModel.pick, exponent }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(goals)

target = Star.spec_suite({
	name: "intTimes-suite",
	properties: [property],
	benches: [
		# Square-and-multiply: a unit base to the power e takes O(log e) steps,
		# never a loop over every multiplication.
		Bench.workload({ name: "minus one to a growing power", cases: [256.U64, 65536, 16777216, 4294967296, 1099511627776, 281474976710656], setup: |e| e.to_i64_wrap() + 1, run: |e| I64.pow_try(-1, e), max_growth: Logarithmic }),
	],
})
