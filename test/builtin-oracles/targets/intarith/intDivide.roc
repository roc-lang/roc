app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import IntModel

## Division for all ten integer types: `div_by`, `div_try`, `div_trunc_by`,
## `div_floor_by`, `div_ceil_by`, `div_ceil_try`, `rem_by`, `mod_by` and
## `is_multiple_of`. The reference divides exactly: I128 truncated division
## with the remainder recomputed by multiplication for widths up to 64 bits,
## and binary long division of two-limb magnitudes for U128 and I128. The
## floored and ceiling quotients and the floored modulus are derived from the
## truncated quotient and the signs. Every operation must allocate nothing.
##
## A crashing variant (division by zero, or a quotient that does not fit,
## such as `lowest / -1`) is called directly where the reference quotient
## exists and fits, and verified to crash in an isolated child process via
## `Star.expect_crash!` where it does not; `div_try` and `div_ceil_try` also
## pin those inputs. `rem_by` and `mod_by` of `lowest` by `-1` are 0, which
## fits, so they are called there.
Input : { a : IntModel.Pick, b : IntModel.Pick }

## A checked quotient, reduced to one shape for both signednesses.
Checked(t) : [Value(t), DivByZero, Overflow]

Quotients(t) : {
	div_by : Try(t, [NotCalled]),
	div_try : Checked(t),
	div_trunc_by : Try(t, [NotCalled]),
	div_floor_by : Try(t, [NotCalled]),
	div_ceil_by : Try(t, [NotCalled]),
	div_ceil_try : Checked(t),
	rem_by : Try(t, [NotCalled]),
	mod_by : Try(t, [NotCalled]),
	is_multiple_of : Bool,
}

judge : IntModel.Width(t, u, m), m, m, Quotients(t) -> List(Str)
	where [t.is_eq : t, t -> Bool]
judge = |w, am, bm, got| {
	model = w.model
	of = w.of
	crashing = |e| if (e.fits) Ok(of(e.value)) else Err(NotCalled)
	checked = |e| if (e.fits) Value(of(e.value)) else Overflow
	expected = match (model.divide)(am, bm) {
		Err(DivByZero) => {
			div_by: Err(NotCalled),
			div_try: DivByZero,
			div_trunc_by: Err(NotCalled),
			div_floor_by: Err(NotCalled),
			div_ceil_by: Err(NotCalled),
			div_ceil_try: DivByZero,
			rem_by: Err(NotCalled),
			mod_by: Err(NotCalled),
			is_multiple_of: (model.same)(am, model.zero),
		}
		Ok(q) => {
			div_by: crashing(q.trunc),
			div_try: checked(q.trunc),
			div_trunc_by: crashing(q.trunc),
			div_floor_by: crashing(q.floor),
			div_ceil_by: crashing(q.ceil),
			div_ceil_try: checked(q.ceil),
			rem_by: Ok(of(q.rem)),
			mod_by: Ok(of(q.modulo)),
			is_multiple_of: (model.same)(q.rem, model.zero),
		}
	}
	[
		("div_by", got.div_by == expected.div_by),
		("div_try", got.div_try == expected.div_try),
		("div_trunc_by", got.div_trunc_by == expected.div_trunc_by),
		("div_floor_by", got.div_floor_by == expected.div_floor_by),
		("div_ceil_by", got.div_ceil_by == expected.div_ceil_by),
		("div_ceil_try", got.div_ceil_try == expected.div_ceil_try),
		("rem_by", got.rem_by == expected.rem_by),
		("mod_by", got.mod_by == expected.mod_by),
		("is_multiple_of", got.is_multiple_of == expected.is_multiple_of),
	].keep_if(|(_, ok)| !ok).map(|(label, _)| label)
}

witness! : List(Str), Str, Str => {}
witness! = |problems, clause, label| {
	if !problems.contains(clause) {
		crash "${label} was not detected by the ${clause} check"
	}
	Star.mark!(label)
}

check_with! : IntModel.Width(t, u, m), Input, (t, t => Checked(t)), (t, t => Checked(t)) => {}
	where [
		t.div_by : t, t -> t,
		t.div_trunc_by : t, t -> t,
		t.div_floor_by : t, t -> t,
		t.div_ceil_by : t, t -> t,
		t.rem_by : t, t -> t,
		t.mod_by : t, t -> t,
		t.is_multiple_of : t, t -> Bool,
		t.is_eq : t, t -> Bool,
	]
check_with! = |w, input, div_try!, div_ceil_try!| {
	model = w.model
	name = model.name
	am = (model.pick)(input.a)
	bm = (model.pick)(input.b)
	a = (w.of)(am)
	b = (w.of)(bm)
	division = (model.divide)(am, bm)
	call! = |fits, label, op| if (fits) Ok(IntModel.none!(label, || op(a, b))) else Err(NotCalled)
	got = match division {
		Err(DivByZero) => {
			div_by: Err(NotCalled),
			div_try: div_try!(a, b),
			div_trunc_by: Err(NotCalled),
			div_floor_by: Err(NotCalled),
			div_ceil_by: Err(NotCalled),
			div_ceil_try: div_ceil_try!(a, b),
			rem_by: Err(NotCalled),
			mod_by: Err(NotCalled),
			is_multiple_of: IntModel.none!("is_multiple_of", || a.is_multiple_of(b)),
		}
		Ok(q) => {
			div_by: call!(q.trunc.fits, "div_by", |x, y| x.div_by(y)),
			div_try: div_try!(a, b),
			div_trunc_by: call!(q.trunc.fits, "div_trunc_by", |x, y| x.div_trunc_by(y)),
			div_floor_by: call!(q.floor.fits, "div_floor_by", |x, y| x.div_floor_by(y)),
			div_ceil_by: call!(q.ceil.fits, "div_ceil_by", |x, y| x.div_ceil_by(y)),
			div_ceil_try: div_ceil_try!(a, b),
			rem_by: call!(Bool.True, "rem_by", |x, y| x.rem_by(y)),
			mod_by: call!(Bool.True, "mod_by", |x, y| x.mod_by(y)),
			is_multiple_of: IntModel.none!("is_multiple_of", || a.is_multiple_of(b)),
		}
	}
	problems = judge(w, am, bm, got)
	if !problems.is_empty() {
		crash "${name} ${(model.show)(am)}, ${(model.show)(bm)}: wrong ${Str.inspect(problems)} in ${Str.inspect(got)}"
	}

	witness!(judge(w, am, bm, { ..got, is_multiple_of: !got.is_multiple_of }), "is_multiple_of", "mutant:is_multiple_of inverted")
	match division {
		Err(DivByZero) => {
			Star.expect_crash!("${name} div_by zero", || a.div_by(b))
			Star.expect_crash!("${name} div_trunc_by zero", || a.div_trunc_by(b))
			Star.expect_crash!("${name} div_floor_by zero", || a.div_floor_by(b))
			Star.expect_crash!("${name} div_ceil_by zero", || a.div_ceil_by(b))
			Star.expect_crash!("${name} rem_by zero", || a.rem_by(b))
			Star.expect_crash!("${name} mod_by zero", || a.mod_by(b))
			Star.mark!("${name} divide by zero")
			witness!(judge(w, am, bm, { ..got, div_try: Value((w.of)(model.zero)) }), "div_try", "mutant:division by zero yields zero")
			if (model.same)(am, model.zero) {
				Star.mark!("${name} zero is a multiple of zero")
				witness!(judge(w, am, bm, { ..got, is_multiple_of: Bool.False }), "is_multiple_of", "mutant:zero is not a multiple of zero")
			}
		}
		Ok(q) => {
			if !q.trunc.fits {
				Star.expect_crash!("${name} div_by overflow", || a.div_by(b))
				Star.expect_crash!("${name} div_trunc_by overflow", || a.div_trunc_by(b))
				Star.mark!("${name} lowest over minus one")
				witness!(judge(w, am, bm, { ..got, div_try: Value(a) }), "div_try", "mutant:lowest over minus one wraps")
				witness!(judge(w, am, bm, { ..got, div_ceil_try: Value(a) }), "div_ceil_try", "mutant:ceiling of lowest over minus one wraps")
				Star.mark!("${name} rem of lowest by minus one")
			}
			if !q.floor.fits {
				Star.expect_crash!("${name} div_floor_by overflow", || a.div_floor_by(b))
			}
			if !q.ceil.fits {
				Star.expect_crash!("${name} div_ceil_by overflow", || a.div_ceil_by(b))
			}
			inexact = !(model.same)(q.rem, model.zero)
			if inexact and !(model.same)(q.floor.value, q.trunc.value) {
				Star.mark!("${name} inexact negative quotient")
				witness!(judge(w, am, bm, { ..got, div_floor_by: got.div_trunc_by }), "div_floor_by", "mutant:floor truncates")
			}
			if inexact and !(model.same)(q.ceil.value, q.trunc.value) {
				Star.mark!("${name} inexact positive quotient")
				witness!(judge(w, am, bm, { ..got, div_ceil_by: got.div_trunc_by, div_ceil_try: Value((w.of)(q.trunc.value)) }), "div_ceil_try", "mutant:ceiling truncates")
			}
			if !(model.same)(q.rem, q.modulo) {
				Star.mark!("${name} mod differs from rem")
				witness!(judge(w, am, bm, { ..got, mod_by: got.rem_by }), "mod_by", "mutant:mod takes the dividend sign")
				witness!(judge(w, am, bm, { ..got, rem_by: got.mod_by }), "rem_by", "mutant:rem takes the divisor sign")
			}
			low_limb = (model.bit_and)(q.rem, (model.sub)((model.power)(64), model.one).value)
			if model.bits == 128 and inexact and (model.same)(low_limb, model.zero) {
				Star.mark!("${name} remainder above the low limb")
				witness!(judge(w, am, bm, { ..got, is_multiple_of: Bool.True }), "is_multiple_of", "mutant:multiple tested on the low limb")
			}
			if !inexact and (model.compare)((model.abs_diff)(bm, model.zero), model.one) == Greater {
				Star.mark!("${name} exact division")
			}
		}
	}
}

check_unsigned! : IntModel.Width(t, u, m), Input => {}
	where [
		t.div_by : t, t -> t,
		t.div_try : t, t -> Try(t, [DivByZero]),
		t.div_trunc_by : t, t -> t,
		t.div_floor_by : t, t -> t,
		t.div_ceil_by : t, t -> t,
		t.div_ceil_try : t, t -> Try(t, [DivByZero]),
		t.rem_by : t, t -> t,
		t.mod_by : t, t -> t,
		t.is_multiple_of : t, t -> Bool,
		t.is_eq : t, t -> Bool,
	]
check_unsigned! = |w, input| {
	reduce = |r| match r {
		Ok(v) => Value(v)
		Err(DivByZero) => DivByZero
	}
	check_with!(
		w,
		input,
		|a, b| reduce(IntModel.none!("div_try", || a.div_try(b))),
		|a, b| reduce(IntModel.none!("div_ceil_try", || a.div_ceil_try(b))),
	)
}

check_signed! : IntModel.Width(t, u, m), Input => {}
	where [
		t.div_by : t, t -> t,
		t.div_try : t, t -> Try(t, [DivByZero, Overflow]),
		t.div_trunc_by : t, t -> t,
		t.div_floor_by : t, t -> t,
		t.div_ceil_by : t, t -> t,
		t.div_ceil_try : t, t -> Try(t, [DivByZero, Overflow]),
		t.rem_by : t, t -> t,
		t.mod_by : t, t -> t,
		t.is_multiple_of : t, t -> Bool,
		t.is_eq : t, t -> Bool,
	]
check_signed! = |w, input| {
	reduce = |r| match r {
		Ok(v) => Value(v)
		Err(DivByZero) => DivByZero
		Err(Overflow) => Overflow
	}
	check_with!(
		w,
		input,
		|a, b| reduce(IntModel.none!("div_try", || a.div_try(b))),
		|a, b| reduce(IntModel.none!("div_ceil_try", || a.div_ceil_try(b))),
	)
}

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

## A third of the divisors are small (-8 to 8), so remainders and inexact
## quotients are common in every width.
divisor : Fuzz.Generator(IntModel.Pick)
divisor = Fuzz.map2(
	Fuzz.u8_in(0, 2),
	IntModel.pick,
	|mode, p| if (mode == 0) IntModel.small_pick((p.lo % 17).to_i64_wrap() - 8) else p,
)

example : Str, IntModel.Pick, IntModel.Pick -> Fuzz.Example(Input)
example = |name, a, b| Fuzz.example({ name, revision: "1", make: || { a, b } })

small : I64 -> IntModel.Pick
small = IntModel.small_pick

goals : List(Str)
goals =
	IntModel.names.join_map(|n| ["${n} divide by zero", "${n} zero is a multiple of zero", "${n} inexact positive quotient", "${n} exact division"])
		.concat(IntModel.signed_names.join_map(|n| ["${n} lowest over minus one", "${n} rem of lowest by minus one", "${n} inexact negative quotient", "${n} mod differs from rem"]))
		.concat(["U128 remainder above the low limb", "I128 remainder above the low limb"])
		.concat([
			"mutant:is_multiple_of inverted",
			"mutant:division by zero yields zero",
			"mutant:zero is not a multiple of zero",
			"mutant:lowest over minus one wraps",
			"mutant:ceiling of lowest over minus one wraps",
			"mutant:floor truncates",
			"mutant:ceiling truncates",
			"mutant:mod takes the dividend sign",
			"mutant:rem takes the divisor sign",
			"mutant:multiple tested on the low limb",
		])

target = Fuzz.target_with!({
	examples: [
		example("seven by two", small(7), small(2)),
		example("minus seven by two", small(-7), small(2)),
		example("seven by minus two", small(7), small(-2)),
		example("minus seven by minus two", small(-7), small(-2)),
		example("seven by zero", small(7), IntModel.zero_pick),
		example("zero by zero", IntModel.zero_pick, IntModel.zero_pick),
		example("lowest by minus one", IntModel.lowest_pick, IntModel.minus_one_pick),
		example("lowest by two", IntModel.lowest_pick, small(2)),
		example("highest by highest", IntModel.highest_pick, IntModel.highest_pick),
		example("highest by lowest", IntModel.highest_pick, IntModel.lowest_pick),
		example("lowest by highest", IntModel.lowest_pick, IntModel.highest_pick),
		example("minus one by highest", IntModel.minus_one_pick, IntModel.highest_pick),
		example("limb boundary", IntModel.power_pick(64, 0), IntModel.power_pick(64, -1)),
		example("eight by four", small(8), small(4)),
		example("remainder of two to the sixty-fourth", IntModel.raw_pick(3, 0), IntModel.power_pick(65, 0)),
		example("cross limb divisor", IntModel.raw_pick(0x9e3779b97f4a7c15, 0xbf58476d1ce4e5b9), IntModel.masked_pick(70, 0x94d049bb133111eb, 0x2545f4914f6cdd1d)),
	],
	name: "intDivide",
	generator: { a: IntModel.pick, b: divisor }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(goals)
