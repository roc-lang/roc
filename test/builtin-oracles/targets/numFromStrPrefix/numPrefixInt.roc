app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import NumText
import Prefix

## Integer prefix parsing (roc-lang/roc#11705) for all ten integer types.
##
## Every input is checked against every integer type, so range independence
## of the token is part of the property. For each type:
## * the result equals the reference scanner and exact-value oracle in
##   NumText.roc: `NotANumber` iff no token, `OutOfRange` iff the token
##   denotes no value of the type, otherwise the value and the exact rest;
## * `T.from_str(token)` agrees (split property), and no longer prefix is
##   accepted by `T.from_str` (maximality);
## * `from_str_prefix` on the input as a `Str` and `from_utf8_prefix` on its
##   bytes agree, and neither allocates or leaks;
## * a `from_str`-accepted body followed by a terminator and any tail parses
##   as the whole body.
check! : Prefix.Case => {}
check! = |case| {
	Prefix.check_int!(case, "U8", U8.highest.to_u128(), 0, Prefix.int_ops(U8.from_str, U8.from_str_prefix, U8.from_utf8_prefix, U8.to_str))
	Prefix.check_int!(case, "I8", 127, 128, Prefix.int_ops(I8.from_str, I8.from_str_prefix, I8.from_utf8_prefix, I8.to_str))
	Prefix.check_int!(case, "U16", U16.highest.to_u128(), 0, Prefix.int_ops(U16.from_str, U16.from_str_prefix, U16.from_utf8_prefix, U16.to_str))
	Prefix.check_int!(case, "I16", 32767, 32768, Prefix.int_ops(I16.from_str, I16.from_str_prefix, I16.from_utf8_prefix, I16.to_str))
	Prefix.check_int!(case, "U32", U32.highest.to_u128(), 0, Prefix.int_ops(U32.from_str, U32.from_str_prefix, U32.from_utf8_prefix, U32.to_str))
	Prefix.check_int!(case, "I32", 2147483647, 2147483648, Prefix.int_ops(I32.from_str, I32.from_str_prefix, I32.from_utf8_prefix, I32.to_str))
	Prefix.check_int!(case, "U64", U64.highest.to_u128(), 0, Prefix.int_ops(U64.from_str, U64.from_str_prefix, U64.from_utf8_prefix, U64.to_str))
	Prefix.check_int!(case, "I64", 9223372036854775807, 9223372036854775808, Prefix.int_ops(I64.from_str, I64.from_str_prefix, I64.from_utf8_prefix, I64.to_str))
	Prefix.check_int!(case, "U128", U128.highest, 0, Prefix.int_ops(U128.from_str, U128.from_str_prefix, U128.from_utf8_prefix, U128.to_str))
	Prefix.check_int!(case, "I128", 170141183460469231731687303715884105727, 170141183460469231731687303715884105728, Prefix.int_ops(I128.from_str, I128.from_str_prefix, I128.from_utf8_prefix, I128.to_str))
}

test! : Prefix.Case => Fuzz.Outcome
test! = |case| {
	if !Prefix.valid(case) {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| check!(case))
	Fuzz.keep
}

## Each width's maximum, minimum and the adjacent values outside it. Every
## input is checked against all ten types.
edges : List((Str, Str))
edges = [
	("U8", 255.U128, 0.U128),
	("I8", 127, 128),
	("U16", 65535, 0),
	("I16", 32767, 32768),
	("U32", 4294967295, 0),
	("I32", 2147483647, 2147483648),
	("U64", 18446744073709551615, 0),
	("I64", 9223372036854775807, 9223372036854775808),
	("I128", 170141183460469231731687303715884105727, 170141183460469231731687303715884105728),
].join_map(
	|(label, positive, negative)| {
		top = [("${label} maximum", "${positive.to_str()};"), ("${label} above maximum", "${(positive + 1).to_str()};")]
		if negative == 0 {
			top
		} else {
			top.concat([("${label} minimum", "-${negative.to_str()};"), ("${label} below minimum", "-${(negative + 1).to_str()};")])
		}
	},
).drop_if(|(label, _)| label == "I128 minimum")

property = Fuzz.target_with!({
	examples: Prefix.examples(
		[
			("U128 maximum", "340282366920938463463374607431768211455,"),
			("I128 minimum", "-170141183460469231731687303715884105728 "),
			("U8 overflow", "256"),
			("negative zero", "-0"),
			("negative unsigned", "-1"),
			("radix", "0x7f!"),
			("no radix digits", "0xg"),
			("negative exponent", "2e-1"),
		].concat(edges),
	),
	name: "numPrefixInt",
	generator: Prefix.case_generator,
	test!,
	show: Prefix.show_case,
}).with_goals(Prefix.goals)

target = Star.suite([
	property,
	Bench.workload({
		name: "integer prefix",
		cases: [128.U64, 256, 512, 1024, 2048, 4096, 8192],
		setup: |n| Str.repeat("0", n).concat("1,tail"),
		run: U128.from_str_prefix,
		max_growth: Linear,
	}),
])
