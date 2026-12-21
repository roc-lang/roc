app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecModel
import Limb
import OraclePolicy

## A composed value, or one shaped as an exact square, an exact square one
## atto away, or a negative number.
Input := { x : DecModel.Piece, shape : U8, nudge : I8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{ x: DecModel.piece, shape: Fuzz.u8_in(0, 3), nudge: Fuzz.i8 }.Fuzz
	}
}

## floor(sqrt(I128.highest)): the largest s whose square is a valid count of attos.
largest_root : U64
largest_root = 13_043_817_825_332_782_212

value : Input -> I128
value = |{ x, shape, nudge }| {
	free = DecModel.attos(x)
	# s attos squared is (s * 10^-9)^2 exactly, so sqrt must return s * 10^9 attos.
	root = (x.lo % (largest_root + 1)).to_i128()
	match shape {
		0 => free
		1 => root * root
		2 => (root * root).minus_wrap(nudge.to_i128())
		_ => if (free > 0) 0 - free else free
	}
}

## The exact contract of truncation to 18 places: r is the largest count of
## attos with (r * 10^-18)^2 <= x, i.e. r^2 <= x * 10^18 < (r + 1)^2.
bracketed : I128, I128 -> Bool
bracketed = |x, r| {
	scaled = Limb.mul(x.to_u128_wrap(), DecModel.scale)
	r >= 0 and Limb.lte(Limb.mul(r.to_u128_wrap(), r.to_u128_wrap()), scaled) and !Limb.lte(Limb.mul(r.to_u128_wrap() + 1, r.to_u128_wrap() + 1), scaled)
}

Observed : { root : Try(Dec, [Skipped]), checked : Try(Dec, [SqrtOfNegative]) }

Failure : [Correct, WrongSqrt, WrongSqrtTry, Allocated]

judge : I128, Observed, U64 -> Failure
judge = |x, o, allocations| {
	root_ok = match o.root {
		Ok(r) => x >= 0 and bracketed(x, Dec.to_attos(r))
		Err(Skipped) => x < 0
	}
	checked_ok = match o.checked {
		Ok(r) => x >= 0 and bracketed(x, Dec.to_attos(r))
		Err(SqrtOfNegative) => x < 0
	}
	if allocations != 0 {
		Allocated
	} else if !root_ok {
		WrongSqrt
	} else if !checked_ok {
		WrongSqrtTry
	} else {
		Correct
	}
}

mutant! : Str, I128, Observed, Failure => {}
mutant! = |goal, x, faulty, failure| {
	if judge(x, faulty, 0) != failure {
		crash "${goal} went undetected for ${Str.inspect(Dec.from_attos(x))}"
	}
	Star.mark!(goal)
}

witness! : I128, Observed => {}
witness! = |x, o| {
	d = Dec.from_attos(x)
	if d == 2 {
		Star.mark!("irrational root")
		# sqrt(2) = 1.414213562373095048801...: rounding gives ...049.
		mutant!("mutant:sqrt-rounds", x, { ..o, root: Ok(1.414213562373095049) }, WrongSqrt)
		# Through F64 the root is 1.4142135623730951.
		mutant!("mutant:sqrt-through-f64", x, { ..o, checked: Ok(1.4142135623730951) }, WrongSqrtTry)
	}
	if x == 1 {
		Star.mark!("one atto")
		mutant!("mutant:sqrt-one-short", x, { ..o, root: Ok(Dec.from_attos(999_999_999)) }, WrongSqrt)
		mutant!("mutant:sqrt-of-raw-attos", x, { ..o, root: Ok(Dec.from_attos(1)) }, WrongSqrt)
	}
	if d == 0.25 {
		Star.mark!("exact square")
		mutant!("mutant:sqrt-try-one-over", x, { ..o, checked: Ok(Dec.from_attos(500_000_000_000_000_001)) }, WrongSqrtTry)
	}
	if d == Dec.highest {
		Star.mark!("highest")
		mutant!("mutant:sqrt-highest-plus-one", x, { ..o, root: Ok(Dec.from_attos(13_043_817_825_332_782_212_349_571_807)) }, WrongSqrt)
	}
	if x == -1 {
		Star.mark!("negative atto")
		mutant!("mutant:sqrt-try-clamps-negative", x, { ..o, checked: Ok(0) }, WrongSqrtTry)
	}
	if x == 0 {
		Star.mark!("zero")
		mutant!("mutant:sqrt-try-rejects-zero", x, { ..o, checked: Err(SqrtOfNegative) }, WrongSqrtTry)
	}
	if judge(x, o, 1) != Allocated {
		crash "a heap allocation went undetected"
	}
	Star.mark!("mutant:allocates")
}

## `Dec.sqrt_try` must be the truncated square root on non-negative inputs
## and `Err(SqrtOfNegative)` exactly on negative ones; `Dec.sqrt` must agree
## wherever it does not crash by contract. Nothing allocates.
test! : Input => Fuzz.Outcome
test! = |input| {
	x = value(input)
	d = Dec.from_attos(x)
	live = Star.live_alloc_count!()
	{ value: o, stats } = Star.measure!(
		"sqrt",
		|| {
			root: if (x >= 0) Ok(Dec.sqrt(d)) else Err(Skipped),
			checked: Dec.sqrt_try(d),
		},
	)
	if Star.live_alloc_count!() != live {
		crash "Dec.sqrt left a live allocation"
	}
	failure = judge(x, o, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes))
	if failure != Correct {
		crash "Dec square root ${Str.inspect(failure)} for ${Str.inspect(d)}: ${Str.inspect(o)}"
	}
	if x < 0 {
		Star.mark!("negative")
	}
	if input.shape == 1 and x > 0 {
		Star.mark!("square")
	}
	witness!(x, o)
	Fuzz.keep
}

sample : Dec -> Input
sample = |d| {
	raw = Dec.to_attos(d)
	Input.{ x: { kind: 1, hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap() }, shape: 0, nudge: 0 }
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "zero", revision: "1", make: || sample(0) }),
		Fuzz.example({ name: "one-atto", revision: "1", make: || sample(Dec.from_attos(1)) }),
		Fuzz.example({ name: "irrational-root", revision: "1", make: || sample(2) }),
		Fuzz.example({ name: "exact-square", revision: "1", make: || sample(0.25) }),
		Fuzz.example({ name: "highest", revision: "1", make: || sample(Dec.highest) }),
		Fuzz.example({ name: "negative-atto", revision: "1", make: || sample(Dec.from_attos(-1)) }),
		Fuzz.example({ name: "lowest", revision: "1", make: || sample(Dec.lowest) }),
		Fuzz.example({ name: "largest-exact-square", revision: "1", make: || Input.{ x: { kind: 0, hi: 0, lo: largest_root }, shape: 1, nudge: 0 } }),
		Fuzz.example({ name: "below-exact-square", revision: "1", make: || Input.{ x: { kind: 0, hi: 0, lo: 1_000_000_007 }, shape: 2, nudge: 1 } }),
	],
	name: "fdDecSqrt",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| Str.inspect(Dec.from_attos(value(input))),
}).with_goals([
	"sqrt",
	"negative",
	"square",
	"irrational root",
	"one atto",
	"exact square",
	"highest",
	"negative atto",
	"zero",
	"mutant:sqrt-rounds",
	"mutant:sqrt-through-f64",
	"mutant:sqrt-one-short",
	"mutant:sqrt-of-raw-attos",
	"mutant:sqrt-try-one-over",
	"mutant:sqrt-highest-plus-one",
	"mutant:sqrt-try-clamps-negative",
	"mutant:sqrt-try-rejects-zero",
	"mutant:allocates",
])
