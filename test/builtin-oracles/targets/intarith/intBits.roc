app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Solve
import pf.Star
import IntModel

## Bitwise operations, shifts and bit counts for all ten integer types:
## `bitwise_and`, `bitwise_or`, `bitwise_xor`, `bitwise_not`, `shl_wrap`,
## `shr_wrap` (arithmetic), `shr_zf_wrap` (logical), `count_leading_zero_bits`,
## `count_trailing_zero_bits` and `count_one_bits`. The reference walks the
## bits with division and remainder by two (never the builtin bit operations),
## shifts by multiplying or dividing by a power of two, and reduces the shift
## count modulo the width as documented. Every operation must allocate
## nothing.
Input : { a : IntModel.Pick, b : IntModel.Pick, shift : Shift }

## A shift count relative to the width: raw, just below, at or above the
## width, near 255, or small.
Shift : { mode : U8, n : U8 }

count : U8, Shift -> U8
count = |bits, s| match s.mode {
	0 => s.n
	1 => bits - 1 - s.n % 4
	2 => bits + s.n % 4
	3 => 255 - s.n % 4
	_ => s.n % 8
}

Bits(t) : {
	bitwise_and : t,
	bitwise_or : t,
	bitwise_xor : t,
	bitwise_not : t,
	shl_wrap : t,
	shr_wrap : t,
	shr_zf_wrap : t,
	count_leading_zero_bits : U8,
	count_trailing_zero_bits : U8,
	count_one_bits : U8,
}

judge : IntModel.Width(t, u, m), m, m, U8, Bits(t) -> List(Str)
	where [t.is_eq : t, t -> Bool]
judge = |w, am, bm, s, got| {
	model = w.model
	of = w.of
	[
		("bitwise_and", got.bitwise_and == of((model.bit_and)(am, bm))),
		("bitwise_or", got.bitwise_or == of((model.bit_or)(am, bm))),
		("bitwise_xor", got.bitwise_xor == of((model.bit_xor)(am, bm))),
		("bitwise_not", got.bitwise_not == of((model.bit_not)(am))),
		("shl_wrap", got.shl_wrap == of((model.shl)(am, s))),
		("shr_wrap", got.shr_wrap == of((model.shr)(am, s))),
		("shr_zf_wrap", got.shr_zf_wrap == of((model.shr_zf)(am, s))),
		("count_leading_zero_bits", got.count_leading_zero_bits == (model.leading)(am)),
		("count_trailing_zero_bits", got.count_trailing_zero_bits == (model.trailing)(am)),
		("count_one_bits", got.count_one_bits == (model.ones)(am)),
	].keep_if(|(_, ok)| !ok).map(|(label, _)| label)
}

witness! : List(Str), Str, Str => {}
witness! = |problems, clause, label| {
	if !problems.contains(clause) {
		crash "${label} was not detected by the ${clause} check"
	}
	Star.mark!(label)
}

check! : IntModel.Width(t, u, m), Input => {}
	where [
		t.bitwise_and : t, t -> t,
		t.bitwise_or : t, t -> t,
		t.bitwise_xor : t, t -> t,
		t.bitwise_not : t -> t,
		t.shl_wrap : t, U8 -> t,
		t.shr_wrap : t, U8 -> t,
		t.shr_zf_wrap : t, U8 -> t,
		t.count_leading_zero_bits : t -> U8,
		t.count_trailing_zero_bits : t -> U8,
		t.count_one_bits : t -> U8,
		t.is_eq : t, t -> Bool,
	]
check! = |w, input| {
	model = w.model
	name = model.name
	bits = model.bits
	of = w.of
	am = (model.pick)(input.a)
	bm = (model.pick)(input.b)
	s = count(bits, input.shift)
	a = of(am)
	b = of(bm)
	got = {
		bitwise_and: IntModel.none!("bitwise_and", || a.bitwise_and(b)),
		bitwise_or: IntModel.none!("bitwise_or", || a.bitwise_or(b)),
		bitwise_xor: IntModel.none!("bitwise_xor", || a.bitwise_xor(b)),
		bitwise_not: IntModel.none!("bitwise_not", || a.bitwise_not()),
		shl_wrap: IntModel.none!("shl_wrap", || a.shl_wrap(s)),
		shr_wrap: IntModel.none!("shr_wrap", || a.shr_wrap(s)),
		shr_zf_wrap: IntModel.none!("shr_zf_wrap", || a.shr_zf_wrap(s)),
		count_leading_zero_bits: IntModel.none!("count_leading_zero_bits", || a.count_leading_zero_bits()),
		count_trailing_zero_bits: IntModel.none!("count_trailing_zero_bits", || a.count_trailing_zero_bits()),
		count_one_bits: IntModel.none!("count_one_bits", || a.count_one_bits()),
	}
	problems = judge(w, am, bm, s, got)
	if !problems.is_empty() {
		crash "${name} ${(model.show)(am)}, ${(model.show)(bm)}, shift ${s.to_str()}: wrong ${Str.inspect(problems)} in ${Str.inspect(got)}"
	}

	zero = model.zero
	witness!(judge(w, am, bm, s, { ..got, count_leading_zero_bits: got.count_leading_zero_bits + 8 }), "count_leading_zero_bits", "mutant:leading zeros counted in a wider register")
	# The complement is -a - 1, never -a.
	witness!(judge(w, am, bm, s, { ..got, bitwise_not: of((model.sub)(zero, am).value) }), "bitwise_not", "mutant:complement is negation")
	if s >= bits and s % bits != 0 {
		Star.mark!("${name} shift beyond the width")
		if !(model.same)((model.shl)(am, s), zero) {
			witness!(judge(w, am, bm, s, { ..got, shl_wrap: of(zero) }), "shl_wrap", "mutant:shift count not reduced modulo the width")
		}
	}
	if s != 0 and s % bits == 0 {
		Star.mark!("${name} shift by a multiple of the width")
	}
	shr = (model.shr)(am, s)
	shr_zf = (model.shr_zf)(am, s)
	if !(model.same)(shr, shr_zf) {
		Star.mark!("${name} arithmetic shift of a negative")
		witness!(judge(w, am, bm, s, { ..got, shr_wrap: got.shr_zf_wrap }), "shr_wrap", "mutant:arithmetic shift fills zeros")
		witness!(judge(w, am, bm, s, { ..got, shr_zf_wrap: got.shr_wrap }), "shr_zf_wrap", "mutant:logical shift keeps the sign")
	}
	# A rotation keeps the bits a shift discards.
	r = s % bits
	if r != 0 {
		rotated = (model.bit_or)((model.shl)(am, r), (model.shr_zf)(am, bits - r))
		if !(model.same)(rotated, (model.shl)(am, r)) {
			witness!(judge(w, am, bm, s, { ..got, shl_wrap: of(rotated) }), "shl_wrap", "mutant:rotation instead of shift")
		}
	}
	if (model.same)(am, zero) {
		Star.mark!("${name} zero has no set bits")
		witness!(judge(w, am, bm, s, { ..got, count_trailing_zero_bits: 0 }), "count_trailing_zero_bits", "mutant:trailing zeros of zero")
		witness!(judge(w, am, bm, s, { ..got, count_leading_zero_bits: bits - 1 }), "count_leading_zero_bits", "mutant:leading zeros of zero")
	}
	if (model.ones)(am) == bits {
		Star.mark!("${name} all bits set")
	}
	if (model.leading)(am) == 0 and (model.trailing)(am) == bits - 1 {
		Star.mark!("${name} top bit only")
	}
	low_byte = (model.bit_and)(am, (model.of_i128)(255))
	if (model.ones)(low_byte) != (model.ones)(am) {
		witness!(judge(w, am, bm, s, { ..got, count_one_bits: (model.ones)(low_byte) }), "count_one_bits", "mutant:ones counted in the low byte only")
	}
	if !(model.same)((model.bit_and)(am, bm), zero) {
		witness!(judge(w, am, bm, s, { ..got, bitwise_xor: got.bitwise_or }), "bitwise_xor", "mutant:exclusive or is inclusive")
	}
	if !(model.same)(am, bm) {
		witness!(judge(w, am, bm, s, { ..got, bitwise_and: got.bitwise_or }), "bitwise_and", "mutant:and is or")
	}
	if (model.trailing)(am) != (model.leading)(am) {
		witness!(judge(w, am, bm, s, { ..got, count_trailing_zero_bits: got.count_leading_zero_bits }), "count_trailing_zero_bits", "mutant:trailing zeros counted from the top")
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	check!(IntModel.u8, input)
	check!(IntModel.i8, input)
	check!(IntModel.u16, input)
	check!(IntModel.i16, input)
	check!(IntModel.u32, input)
	check!(IntModel.i32, input)
	check!(IntModel.u64, input)
	check!(IntModel.i64, input)
	check!(IntModel.u128, input)
	check!(IntModel.i128, input)
	Fuzz.keep
}

example : Str, IntModel.Pick, IntModel.Pick, U8, U8 -> Fuzz.Example(Input)
example = |name, a, b, mode, n| Fuzz.example({ name, revision: "1", make: || { a, b, shift: { mode, n } } })

goals : List(Str)
goals =
	IntModel.names.join_map(|n| ["${n} shift beyond the width", "${n} shift by a multiple of the width", "${n} zero has no set bits", "${n} all bits set", "${n} top bit only"])
		.concat(IntModel.signed_names.map(|n| "${n} arithmetic shift of a negative"))
		.concat([
			"mutant:leading zeros counted in a wider register",
			"mutant:complement is negation",
			"mutant:shift count not reduced modulo the width",
			"mutant:arithmetic shift fills zeros",
			"mutant:logical shift keeps the sign",
			"mutant:rotation instead of shift",
			"mutant:trailing zeros of zero",
			"mutant:leading zeros of zero",
			"mutant:ones counted in the low byte only",
			"mutant:exclusive or is inclusive",
			"mutant:and is or",
			"mutant:trailing zeros counted from the top",
		])

bit_vars = { a: Solve.u32, b: Solve.u32 }.Solve

## Schema-validated `Solve.rule` constraining the proved domain to distinct pairs.
distinct_pair = Solve.rule(bit_vars, "a != b")

## Schema-validated `Solve.rule` stating De Morgan's law over `a` and `b`.
demorgan_rule = Solve.rule(bit_vars, "~(a & b) == (~a) | (~b)")

## Paired `Solve.prove_and_check_derived` target proving De Morgan's law for all
## distinct `U32` pairs and cross-checking the compiled `U32` operations.
demorgan_pair = Solve.prove_and_check_derived({
	name: "intBits-demorgan",
	vars: bit_vars,
	given: distinct_pair,
	symbolic: |v| v.a.bitwise_and(v.b).bitwise_not(),
	claim: |v, res| {
		expected = v.a.bitwise_not().bitwise_or(v.b.bitwise_not())
		Solve.logic("${res.eq(expected)} and ${demorgan_rule(v)}")
	},
	concrete: |v| v.a.value().to_u32_wrap().bitwise_and(v.b.value().to_u32_wrap()).bitwise_not().to_u64(),
})

property = Fuzz.target_with!({
	examples: [
		example("all ones by the width", IntModel.minus_one_pick, IntModel.zero_pick, 2, 0),
		example("zero by one", IntModel.zero_pick, IntModel.minus_one_pick, 4, 1),
		example("top bit to the bottom", IntModel.power_pick(127, 0), IntModel.highest_pick, 1, 0),
		example("lowest right by one", IntModel.lowest_pick, IntModel.lowest_pick, 4, 1),
		example("one past the width", IntModel.one_pick, IntModel.highest_pick, 2, 1),
		example("negative by 255", IntModel.small_pick(-3), IntModel.small_pick(5), 3, 0),
		example("limb crossing", IntModel.power_pick(63, 0), IntModel.power_pick(64, 0), 4, 1),
		example("random", IntModel.raw_pick(0x9e3779b97f4a7c15, 0xbf58476d1ce4e5b9), IntModel.raw_pick(0x94d049bb133111eb, 0x2545f4914f6cdd1d), 0, 77),
	],
	name: "intBits",
	generator: { a: IntModel.pick, b: IntModel.pick, shift: { mode: Fuzz.u8_in(0, 4), n: Fuzz.u8 }.Fuzz }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(goals)

target = Star.spec_suite({
	name: "intBits-suite",
	proofs: [demorgan_pair],
	properties: [property],
})
