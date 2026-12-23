app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import NumText
import Prefix
import OraclePolicy

## Ownership of `rest` for the numeric prefix parsers (roc-lang/roc#11705).
##
## `rest` is a slice of the borrowed input. For every numeric type, and for
## small (<= 23 byte) and heap inputs, unique and shared inputs, and inputs
## that are themselves seamless slices (`Str.drop_prefix`, `List.drop_first`,
## or an earlier `rest`), this target checks that:
## * parsing allocates nothing, and `rest` has the right bytes and
##   `Str.count_utf8_bytes`;
## * growing `rest` (concat/append) gives the right contents and leaves the
##   input and every alias of it unchanged, on success and on error;
## * `rest` stays valid after the input is dropped;
## * a chain of prefix parses over successive `rest` slices matches the same
##   chain over fresh copies;
## * nothing leaks (whole check, plus the platform's per-input check).
Case : { body : List(U8), junk : List(U8), shape : U8, tail : List(U8) }

generator : Fuzz.Generator(Case)
generator = {
	body: Fuzz.map2(Prefix.token_pieces(8), Prefix.pieces(6), List.concat),
	junk: Fuzz.map(Fuzz.u64_in(0, 40), |n| List.repeat('#', n)),
	shape: Fuzz.u8_in(0, 3),
	tail: Prefix.pieces(3),
}.Fuzz

## The input under test in one of three allocation shapes: a fresh unique
## copy, a copy with heap capacity, or a seamless slice after `junk`. Shape 3
## is a seamless slice whose parent buffer is kept alive by an alias (see
## `check_list!`).
shaped_list : Case -> List(U8)
shaped_list = |case| match case.shape {
	0 => case.body.map(|b| b)
	1 => List.with_capacity(64).concat(case.body)
	_ => case.junk.concat(case.body).drop_first(case.junk.len())
}

shaped_str : Case -> Str
shaped_str = |case| {
	s = Str.from_utf8_lossy(case.body)
	match case.shape {
		0 => Str.from_utf8_lossy(s.to_utf8().map(|b| b))
		1 => Str.with_capacity(64).concat(s)
		_ => {
			junk = Str.from_utf8_lossy(case.junk)
			junk.concat(s).drop_prefix(junk)
		}
	}
}

## Check that growing a borrowed suffix leaves the original alias and
## backing store intact. Split the diagnoses so each mutation must fail
## for the expected reason, even when the logical contents are identical.
Verdict : [Correct, Copied, CorruptAlias, CorruptBacking]

judge : List(U8), List(U8), List(U8), List(U8), U64, U64 -> Verdict
judge = |original, alias, snapshot, holder, allocs, bytes|
	if allocs != 0 or bytes != 0 {
		Copied
	} else if original != alias {
		CorruptAlias
	} else if snapshot != holder {
		CorruptBacking
	} else {
		Correct
	}

## The ownership probes use the same token boundaries as the value checks.
## Otherwise every empty remainder would look like a valid suffix.
remainder : Str, List(U8) -> List(U8)
remainder = |label, bytes| {
	len = match label {
		"F32" | "F64" => NumText.float_token(bytes).len
		"Dec" => NumText.dec_token(bytes).len
		_ => NumText.int_token(bytes).len
	}
	bytes.drop_first(len)
}

check_list! : Str, Case, Prefix.Ops(a) => {}
check_list! = |label, case, ops| {
	holder = case.junk.concat(case.body)
	holder_copy = holder.map(|b| b)
	input = if (case.shape == 3) holder.drop_first(case.junk.len()) else shaped_list(case)
	original = input.map(|b| b)
	alias = input
	{ value: result, stats: allocations_stats } = Star.measure!("result", || (ops.utf8_prefix)(input))
	allocations = allocations_stats.allocs + allocations_stats.reallocs
	if OraclePolicy.lss_violated(allocations != 0 or allocations_stats.requested_bytes != 0) {
		crash "${label}.from_utf8_prefix allocated ${allocations.to_str()} times"
	}
	match result {
		Ok({ rest, .. }) => {
			if remainder(label, original) != rest {
				crash "${label}: rest ${Str.inspect(rest)} is not the expected suffix of ${Str.inspect(original)}"
			}
			grown = rest.append('!').concat(case.tail)
			if grown != rest.concat(['!']).concat(case.tail) or grown.drop_last(case.tail.len() + 1) != original.drop_first(original.len() - rest.len()) {
				crash "${label}: growing rest gave ${Str.inspect(grown)}"
			}
		}
		Err(_) => {}
	}
	if input != original or judge(original, alias, holder_copy, holder, OraclePolicy.measured_allocations(allocations), OraclePolicy.measured_allocations(allocations_stats.requested_bytes)) != Correct {
		crash "${label}: parsing or growing rest changed the input: ${Str.inspect(alias)} vs ${Str.inspect(original)}"
	}
	if label == "U64" and case.shape == 3 and case.body.len() > 23 and !case.junk.is_empty() {
		match result {
			Ok({ rest, .. }) if !rest.is_empty() => {
				if judge(original, alias, holder_copy, holder, 1, rest.len()) != Copied {
					crash "copying the remainder went undetected"
				}
				Star.mark!("mutant:copy remainder")
				if judge(original, alias.append('!'), holder_copy, holder, 0, 0) != CorruptAlias {
					crash "growing the input through an alias went undetected"
				}
				Star.mark!("mutant:grow alias")
				if judge(original, alias, holder_copy, holder.drop_first(case.junk.len()), 0, 0) != CorruptBacking {
					crash "overwriting the backing prefix went undetected"
				}
				Star.mark!("mutant:lose prefix")
			}
			_ => {}
		}
	}
}

check_str! : Str, Case, Prefix.Ops(a) => {}
check_str! = |label, case, ops| {
	junk = Str.from_utf8_lossy(case.junk)
	holder = junk.concat(Str.from_utf8_lossy(case.body))
	holder_bytes = holder.to_utf8().map(|b| b)
	input = if (case.shape == 3) holder.drop_prefix(junk) else shaped_str(case)
	original = input.to_utf8().map(|b| b)
	alias = input
	{ value: result, stats: allocations_stats } = Star.measure!("result", || (ops.str_prefix)(input))
	allocations = allocations_stats.allocs + allocations_stats.reallocs
	if OraclePolicy.lss_violated(allocations != 0 or allocations_stats.requested_bytes != 0) {
		crash "${label}.from_str_prefix allocated ${allocations.to_str()} times"
	}
	match result {
		Ok({ rest, .. }) => {
			rest_bytes = rest.to_utf8()
			if rest.count_utf8_bytes() != rest_bytes.len() or remainder(label, original) != rest_bytes {
				crash "${label}: rest ${Str.inspect(rest)} (count ${rest.count_utf8_bytes().to_str()}) is not the expected suffix of ${Str.inspect(input)}"
			}
			tail = Str.from_utf8_lossy(case.tail)
			grown = rest.concat("!").concat(tail)
			if grown.to_utf8() != rest_bytes.append('!').concat(tail.to_utf8()) {
				crash "${label}: growing rest gave ${Str.inspect(grown)}"
			}
		}
		Err(_) => {}
	}
	if alias.to_utf8() != original or input.to_utf8() != original or holder.to_utf8() != holder_bytes {
		crash "${label}: parsing or growing rest changed the input"
	}
}

## `rest` must stay valid once the only other reference to the input is gone.
rest_after_drop! : Case, Prefix.Ops(a) => List(U8)
rest_after_drop! = |case, ops| {
	input = shaped_str(case)
	{ value: parsed, stats } = Star.measure!("drop string", || (ops.str_prefix)(input))
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "prefix parsing an unaliased string allocated"
	}
	match parsed {
		Ok({ rest, .. }) => rest.concat("!").to_utf8()
		Err(_) => []
	}
}

rest_after_drop_list! : Case, Prefix.Ops(a) => List(U8)
rest_after_drop_list! = |case, ops| {
	input = shaped_list(case)
	{ value: parsed, stats } = Star.measure!("drop bytes", || (ops.utf8_prefix)(input))
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "prefix parsing an unaliased byte list allocated"
	}
	match parsed {
		Ok({ rest, .. }) => rest.append('!')
		Err(_) => []
	}
}

## Parse a chain of numbers, stepping over one byte after each, and return
## every observation. `fresh` copies each intermediate input first, so the
## slice chain can be compared with a chain over unshared, unsliced lists.
chain : List(U8), Prefix.Ops(a), Bool -> List(Prefix.Obs)
chain = |start, ops, fresh| {
	var $input = start
	var $out = []
	var $steps = 0
	while $steps < 8 {
		current = if (fresh) $input.map(|b| b) else $input
		obs = Prefix.observe_list((ops.utf8_prefix)(current), ops.render)
		$out = $out.append(obs)
		$input = match (ops.utf8_prefix)(current) {
			Ok({ rest, .. }) => rest.drop_first(1)
			Err(_) => current.drop_first(1)
		}
		$steps = $steps + 1
	}
	$out
}

## Find the next scalar boundary without splitting multibyte delimiters.
skip_scalar : Str -> Str
skip_scalar = |s| {
	for count in (1.U64).until(5) {
		match s.drop_first_bytes(count) {
			Ok(rest) => return rest
			Err(BadUtf8) => {}
		}
	}
	crash "scalar exceeds four bytes"
}

str_chain : Str, Prefix.Ops(a) -> List(Prefix.Obs)
str_chain = |start, ops| {
	var $input = start
	var $out = []
	var $steps = 0
	while $steps < 8 {
		obs = Prefix.observe_str((ops.str_prefix)($input), ops.render)
		$out = $out.append(obs)
		next = match (ops.str_prefix)($input) {
			Ok({ rest, .. }) => rest
			Err(_) => $input
		}
		$input = skip_scalar(next)
		$steps = $steps + 1
	}
	$out
}

check_type! : Str, Case, Prefix.Ops(a) => {}
check_type! = |label, case, ops| {
	check_list!(label, case, ops)
	check_str!(label, case, ops)
	list_rest = rest_after_drop_list!(case, ops)
	if !list_rest.is_empty() and remainder(label, case.body).append('!') != list_rest {
		crash "${label}: rest of a dropped list is ${Str.inspect(list_rest)}"
	}
	str_rest = rest_after_drop!(case, ops)
	if !str_rest.is_empty() and remainder(label, Str.from_utf8_lossy(case.body).to_utf8()).append('!') != str_rest {
		crash "${label}: rest of a dropped Str is ${Str.inspect(str_rest)}"
	}
	input = shaped_list(case)
	if chain(input, ops, Bool.False) != chain(input, ops, Bool.True) {
		crash "${label}: a chain over rest slices differs from the same chain over fresh copies"
	}
	s = shaped_str(case)
	lossy = Str.from_utf8_lossy(case.body).to_utf8()
	if str_chain(s, ops) != str_chain(Str.from_utf8_lossy(lossy), ops) {
		crash "${label}: a Str chain over seamless slices differs from one over a fresh string"
	}
}

f32_bits : F32 -> Str
f32_bits = |v| v.to_bits().to_str()

f64_bits : F64 -> Str
f64_bits = |v| v.to_bits().to_str()

check! : Case => {}
check! = |case| {
	check_type!("U8", case, Prefix.int_ops(U8.from_str, U8.from_str_prefix, U8.from_utf8_prefix, U8.to_str))
	check_type!("I8", case, Prefix.int_ops(I8.from_str, I8.from_str_prefix, I8.from_utf8_prefix, I8.to_str))
	check_type!("U16", case, Prefix.int_ops(U16.from_str, U16.from_str_prefix, U16.from_utf8_prefix, U16.to_str))
	check_type!("I16", case, Prefix.int_ops(I16.from_str, I16.from_str_prefix, I16.from_utf8_prefix, I16.to_str))
	check_type!("U32", case, Prefix.int_ops(U32.from_str, U32.from_str_prefix, U32.from_utf8_prefix, U32.to_str))
	check_type!("I32", case, Prefix.int_ops(I32.from_str, I32.from_str_prefix, I32.from_utf8_prefix, I32.to_str))
	check_type!("U64", case, Prefix.int_ops(U64.from_str, U64.from_str_prefix, U64.from_utf8_prefix, U64.to_str))
	check_type!("I64", case, Prefix.int_ops(I64.from_str, I64.from_str_prefix, I64.from_utf8_prefix, I64.to_str))
	check_type!("U128", case, Prefix.int_ops(U128.from_str, U128.from_str_prefix, U128.from_utf8_prefix, U128.to_str))
	check_type!("I128", case, Prefix.int_ops(I128.from_str, I128.from_str_prefix, I128.from_utf8_prefix, I128.to_str))
	check_type!("Dec", case, Prefix.dec_ops)
	check_type!("F32", case, Prefix.int_ops(F32.from_str, F32.from_str_prefix, F32.from_utf8_prefix, f32_bits))
	check_type!("F64", case, Prefix.int_ops(F64.from_str, F64.from_str_prefix, F64.from_utf8_prefix, f64_bits))
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.shape > 3 or case.body.len() > 1024 or case.tail.len() > 256 or case.junk.len() > 64 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| check!(case))
	# The remainder model must place these boundaries differently for the
	# families, or a parser that misplaces them would go unnoticed.
	if case.body == "1.,2".to_utf8() {
		if remainder("I8", case.body) != ".,2".to_utf8() or remainder("Dec", case.body) != ",2".to_utf8() {
			crash "the remainder model misplaced the point"
		}
		Star.mark!("mutant:misplace point")
	}
	if case.body == "-Infinity,1".to_utf8() {
		if remainder("F64", case.body) != ",1".to_utf8() {
			crash "the remainder model shortened infinity"
		}
		Star.mark!("mutant:shorten infinity")
	}
	match case.shape {
		0 => Star.mark!("unique")
		1 => Star.mark!("reserved")
		2 => Star.mark!("sliced")
		_ => Star.mark!("shared")
	}
	Fuzz.keep
}

property = Fuzz.target_with!({
	examples: [
		("empty", "", 0.U8),
		("short", "1,2,3", 0),
		("multibyte delimiters", "1é2€3🦆4", 2),
		("inline boundary", "12,".concat(Str.repeat("x", 20)), 0),
		("first heap byte", "12,".concat(Str.repeat("x", 21)), 0),
		("capacity", "1,2,3", 1),
		("slice", "1,2,3,4,5,6,7,8,9,10,11,12", 2),
		("shared heap", "12,abcdefghijklmnopqrstuvwxyz", 3),
		("malformed", "bad token", 3),
		("overflow", "1e99999999999999999999999999", 2),
		("trailing point", "1.,2", 0),
		("separator", "1_2,3", 1),
		("infinity", "-Infinity,1", 3),
	].map(|(name, text, shape)| Fuzz.example({ name, revision: "1", make: || { body: text.to_utf8(), shape, junk: List.repeat(35.U8, 29), tail: "🦆".to_utf8() } })),
	name: "numPrefixAlloc",
	generator,
	test!,
	show: |case| "body=${NumText.show_bytes(case.body)} junk=${case.junk.len().to_str()} shape=${case.shape.to_str()} tail=${NumText.show_bytes(case.tail)}",
}).with_goals(["result", "drop bytes", "drop string", "unique", "reserved", "sliced", "shared", "mutant:copy remainder", "mutant:grow alias", "mutant:lose prefix", "mutant:misplace point", "mutant:shorten infinity"])

target = Star.suite([
	property,
	Bench.workload({
		name: "shared suffix",
		cases: [128.U64, 256, 512, 1024, 2048, 4096, 8192],
		setup: |n| "42,".concat(Str.repeat("a", n)).to_utf8(),
		run: |input| U64.from_utf8_prefix(input).map_ok(|v| v.rest.append(33)),
		max_growth: Linear,
	}),
])
