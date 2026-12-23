app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import RecordFormat
import OraclePolicy

## The record-field intrinsics a custom format uses to resolve keys:
## `FieldNames.iter`, `for_size`, `shortest_name`, `longest_name`,
## `rename_fields` and `FieldName.name`, driven through RecordFormat while
## the derived parser decodes `{ alpha : U64, beta_gamma : Str, c : Str }`.
##
## * `iter` yields exactly the declared field names, `for_size(n)` exactly
##   those of byte length n, and the bounds are the shortest and longest
##   name lengths; after `rename_fields` all of them report the renamed
##   names.
## * A `Field` returned for a name decodes that field: the decoded record
##   equals an independent scan of the tokens, in which keys that are not
##   field names are skipped with their value, a field name without a value
##   or a non-number for `alpha` fails with `Bad`, and an absent field fails
##   with `Missing(<renamed name>)`.
Pair : { key : U8, value : List(U8), number : U64, raw : U8 }

Input : { pairs : List(Pair), mode : U8, dangling : U8 }

Rec : { alpha : U64, beta_gamma : Str, c : Str }

fields : List(Str)
fields = ["alpha", "beta_gamma", "c"]

keys : List(Str)
keys = ["alpha", "beta_gamma", "c", "delta", "ALPHA", "BETA_GAMMA", "C", "alphb", "", "beta_gammb"]

key_of : U8 -> Str
key_of = |k| keys.get(k.to_u64() % keys.len()) ?? "c"

format_of : U8 -> RecordFormat
format_of = |m| if (m % 2 == 0) Exact else Upper

renamed : U8, Str -> Str
renamed = |mode, name| if (mode % 2 == 0) name else RecordFormat.upper(name)

tokens_of : Input -> List(Str)
tokens_of = |input| {
	body = input.pairs.join_map(
		|p| {
			key = key_of(p.key)
			value = if ((key == "alpha" or key == "ALPHA") and p.raw % 4 == 0) "x${p.number.to_str()}" else if (key == "alpha" or key == "ALPHA" or p.raw % 2 == 1) p.number.to_str() else Str.from_utf8_lossy(p.value.map(|b| 0x21 + b % 94))
			[key, value]
		},
	)
	if (input.dangling % 2 == 1) body.append(key_of(input.dangling // 2)) else body
}

Expected : [Value(Rec), Bad, Missing(List(Str)), Unspecified]

digits : Str -> Try(U64, {})
digits = |text| {
	bytes = text.to_utf8()
	if bytes.is_empty() or !bytes.all(|b| b >= '0' and b <= '9') {
		return Err({})
	}
	var $n = 0.U64
	for b in bytes {
		$n = match $n.times_try(10) {
			Ok(t) =>
				match t.plus_try((b - '0').to_u64()) {
					Ok(next) => next
					Err(_) => return Err({})
				}
			Err(_) => return Err({})
		}
	}
	Ok($n)
}

expected : U8, List(Str) -> Expected
expected = |mode, tokens| {
	var $alpha = []
	var $beta = []
	var $c = []
	var $i = 0
	while $i < tokens.len() {
		key = tokens.get($i) ?? ""
		value = tokens.get($i + 1)
		known = fields.find_first(|f| renamed(mode, f) == key)
		match (known, value) {
			(Ok(_), Err(_)) => return Bad
			(Ok("alpha"), Ok(v)) =>
				match digits(v) {
					Ok(n) => {
						$alpha = $alpha.append(n)
					}
					Err(_) => return Bad
				}
			(Ok("beta_gamma"), Ok(v)) => {
				$beta = $beta.append(v)
			}
			(Ok(_), Ok(v)) => {
				$c = $c.append(v)
			}
			(Err(_), _) => {}
		}
		$i = $i + 2
	}
	if $alpha.len() > 1 or $beta.len() > 1 or $c.len() > 1 {
		return Unspecified
	}
	match ($alpha, $beta, $c) {
		([alpha], [beta_gamma], [c]) => Value({ alpha, beta_gamma, c })
		_ => Missing([("alpha", $alpha.is_empty()), ("beta_gamma", $beta.is_empty()), ("c", $c.is_empty())].keep_if(|(_, absent)| absent).map(|(f, _)| renamed(mode, f)))
	}
}

## Format with a phantom `_shape` parameter carried in a function payload
## that `parse_record_field` never ties to its `fields` argument (#14043).
PhantomFieldFmt(f) := [Default(f)].{
	missing_field : PhantomFieldFmt(f), Str -> [Missing(Str), Bad]
	missing_field = |_, name| Missing(name)

	rename_field : PhantomFieldFmt(f), Str -> Str
	rename_field = |_, name| name

	parse_str : PhantomFieldFmt(f), List(Str) -> Try({ value : Str, rest : List(Str) }, [Missing(Str), Bad])
	parse_str = |_, tokens| match tokens {
		[value, ..] => Ok({ value, rest: tokens.drop_first(1) })
		[] => Err(Bad)
	}

	parse_u64 : PhantomFieldFmt(f), List(Str) -> Try({ value : U64, rest : List(Str) }, [Missing(Str), Bad])
	parse_u64 = |_, tokens| match tokens {
		[text, ..] =>
			match U64.from_str(text) {
				Ok(value) => Ok({ value, rest: tokens.drop_first(1) })
				Err(_) => Err(Bad)
			}
		[] => Err(Bad)
	}

	parse_record_start : PhantomFieldFmt(f), List(Str) -> Try([Counted({ len : U64, rest : List(Str) }), Uncounted(List(Str))], [Missing(Str), Bad])
	parse_record_start = |_, tokens| Ok(Uncounted(tokens))

	parse_record_field : PhantomFieldFmt(f),
	Encoding.FieldName.FieldNames(_shape),
	List(Str) -> Try(
		[
			Field({ field : Encoding.FieldName(_shape), rest : List(Str) }),
			TryField({ name : Str, rest : List(Str) }),
			TryFieldCaseless({ name : Str, rest : List(Str) }),
			Continue(List(Str)),
			Done(List(Str)),
		],
		[Missing(Str), Bad],
	)
	parse_record_field = |format, field_names, tokens| {
		ok = match format {
			Default(_phantom_fn) => Bool.True
		}
		if !ok {
			return Err(Bad)
		}
		match tokens {
			[] => Ok(Done([]))
			[key, ..] => {
				rest = tokens.drop_first(1)
				match List.from_iter(Encoding.FieldName.FieldNames.for_size(field_names, key.count_utf8_bytes())).find_first(|fld| Encoding.FieldName.name(fld) == key) {
					Ok(field) => Ok(Field({ field, rest }))
					Err(_) => Ok(Continue(rest.drop_first(1)))
				}
			}
		}
	}

	parse_record_after_field : PhantomFieldFmt(f), List(Str) -> Try([Continue(List(Str)), Done(List(Str))], [Missing(Str), Bad])
	parse_record_after_field = |_, tokens| Ok(Continue(tokens))

	skip_record_field : PhantomFieldFmt(f), List(Str) -> Try(List(Str), [Missing(Str), Bad])
	skip_record_field = |_, tokens| Ok(tokens.drop_first(1))
}

phantom_count_names : Encoding.FieldName.FieldNames(shape) -> U64
phantom_count_names = |_| 3

decode_phantom : PhantomFieldFmt(f), List(Str) -> Try({ value : a, rest : List(Str) }, [Missing(Str), Bad])
	where [a.parser_for : PhantomFieldFmt(f) -> (List(Str) -> Try({ value : a, rest : List(Str) }, [Missing(Str), Bad]))]
decode_phantom = |format, tokens| {
	Shape : a
	Shape.parser_for(format)(tokens)
}

decode : RecordFormat, List(Str) -> Try({ value : a, rest : RecordFormat.State }, [Missing(Str), Bad])
	where [a.parser_for : RecordFormat -> (RecordFormat.State -> Try({ value : a, rest : RecordFormat.State }, [Missing(Str), Bad]))]
decode = |format, tokens| {
	Shape : a
	parser = Shape.parser_for(format)
	parser(RecordFormat.start(tokens))
}

## What the intrinsics must report for the declared fields.
observations : U8 -> List(Str)
observations = |mode| {
	names = fields.map(|f| renamed(mode, f))
	[
		"iter: ${RecordFormat.listed(names)}",
		"shortest: 1",
		"longest: 10",
	].concat(List.from_iter((0.U64).until(13)).map(|n| "size ${n.to_str()}: ${RecordFormat.listed(names.keep_if(|f| f.count_utf8_bytes() == n))}"))
}

Verdict : [Correct, WrongValue, WrongError, AcceptedBad, SpuriousError]

judge : Expected, Try(Rec, [Missing(Str), Bad]) -> Verdict
judge = |want, got| match (want, got) {
	(Unspecified, _) => Correct
	(Value(x), Ok(y)) => if (x == y) Correct else WrongValue
	(Value(_), Err(_)) => SpuriousError
	(_, Ok(_)) => AcceptedBad
	(Bad, Err(Bad)) => Correct
	(Missing(names), Err(Missing(name))) => if (names.contains(name)) Correct else WrongError
	_ => WrongError
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.pairs.len() > 10 or input.pairs.any(|p| p.value.len() > 12) {
		return Fuzz.reject
	}
	mode = input.mode % 2
	format = format_of(mode)
	tokens = tokens_of(input)
	want = expected(mode, tokens)
	decoded = Star.measure!("decode record", || decode(format, tokens))
	if OraclePolicy.lss_violated(decoded.stats.allocs + decoded.stats.reallocs > 16 * tokens.len() + 64 or decoded.stats.requested_bytes > 1024 * tokens.len() + 4096) {
		crash "record decoding exceeded its budget: ${Str.inspect(decoded.stats)}"
	}
	got = decoded.value.map_ok(|r| r.value)
	verdict = judge(want, got)
	if verdict != Correct {
		crash "${Str.inspect(verdict)} for ${Str.inspect(tokens)}: expected ${Str.inspect(want)}, got ${Str.inspect(got)}"
	}
	required = observations(mode)
	match decoded.value {
		Ok({ rest, .. }) => {
			seen = RecordFormat.seen_of(rest)
			if seen != required {
				crash "the field-name intrinsics reported ${Str.inspect(seen)}, expected ${Str.inspect(required)}"
			}
			if RecordFormat.tokens_of(rest) != [] {
				crash "decoding left tokens behind"
			}
			Star.mark!("intrinsics observed")
			if seen.map(|s| if (s.starts_with("size ")) "${s.split_first(":").map_ok(|p| p.before) ?? s}: ${RecordFormat.listed(fields.map(|f| renamed(mode, f)))}" else s) == required {
				crash "a size-blind for_size went undetected"
			}
			Star.mark!("mutant:for_size ignores the size")
			if seen.map(|s| if (s == "shortest: 1") "shortest: 10" else if (s == "longest: 10") "longest: 1" else s) == required {
				crash "swapped name bounds went undetected"
			}
			Star.mark!("mutant:swapped name bounds")
			if mode == 1 {
				if observations(0) == required {
					crash "an ignored rename went undetected"
				}
				Star.mark!("mutant:rename ignored")
			}
		}
		Err(_) => {}
	}
	match want {
		Value(expected_rec) => {
			Star.mark!(if (mode == 0) "decoded exact names" else "decoded renamed names")
			if mode == 0 {
				ph_res : Try({ value : Rec, rest : List(Str) }, [Missing(Str), Bad])
				ph_res = decode_phantom(PhantomFieldFmt.Default(phantom_count_names), tokens)
				ph_single : Try({ value : { foo_bar : Str }, rest : List(Str) }, [Missing(Str), Bad])
				ph_single = decode_phantom(PhantomFieldFmt.Default(phantom_count_names), ["foo_bar", expected_rec.c])
				if ph_res.map_ok(|r| r.value) != Ok(expected_rec) or ph_single.map_ok(|r| r.value) != Ok({ foo_bar: expected_rec.c }) {
					crash "phantom _shape FieldNames format failed: ${Str.inspect(ph_res)}, ${Str.inspect(ph_single)}"
				}
				Star.mark!("phantom _shape")
			}
			typo_tokens = tokens.map(|t| if (t == "alpha") "alphb" else t)
			typo_got = decode(AnyCandidate, typo_tokens).map_ok(|r| r.value)
			if judge(Missing(["alpha"]), typo_got) == Correct {
				crash "a same-size typo candidate went undetected"
			}
			Star.mark!("mutant:first candidate of the right size")
		}
		Bad => Star.mark!("bad token")
		Missing(_) => Star.mark!("missing field")
		Unspecified => Star.mark!("repeated field")
	}
	Fuzz.keep
}

pair : U8, Str, U64, U8 -> Pair
pair = |key, value, number, raw| { key, value: value.to_utf8(), number, raw }

example : Str, List(Pair), U8, U8 -> Fuzz.Example(Input)
example = |name, pairs, mode, dangling| Fuzz.example({ name, revision: "1", make: || { pairs, mode, dangling } })

complete : List(Pair)
complete = [pair(0, "", 42, 1), pair(1, "bg", 0, 0), pair(2, "see", 0, 0)]

upper_complete : List(Pair)
upper_complete = [pair(4, "", 42, 1), pair(5, "bg", 0, 0), pair(6, "see", 0, 0)]

property = Fuzz.target_with!({
	name: "heFieldNames",
	generator: {
		pairs: Fuzz.list({ key: Fuzz.u8, value: Fuzz.list(Fuzz.u8, 6), number: Fuzz.u64, raw: Fuzz.u8 }.Fuzz, 6),
		mode: Fuzz.u8,
		dangling: Fuzz.u8,
	}.Fuzz,
	examples: [
		example("all fields", complete, 0, 0),
		example("all fields renamed", upper_complete, 1, 0),
		example("unknown keys skipped", [pair(3, "x", 0, 0), pair(8, "y", 0, 0)].concat(complete), 0, 0),
		example("same-size near misses", complete.concat([pair(7, "", 5, 1), pair(9, "nb", 0, 0)]), 0, 0),
		example("lower names in renamed mode", complete.concat(upper_complete.drop_first(1)), 1, 0),
		example("missing c", complete.take_first(2), 0, 0),
		example("nothing", [], 1, 0),
		example("bad number", [pair(0, "", 9, 0)].concat(complete.drop_first(1)), 0, 0),
		example("dangling field name", complete, 0, 5),
		example("dangling unknown key", complete, 0, 7),
		example("repeated field", complete.concat([pair(2, "again", 0, 0)]), 0, 0),
	],
	test!,
	show: Str.inspect,
}).with_goals([
	"decode record",
	"intrinsics observed",
	"decoded exact names",
	"decoded renamed names",
	"phantom _shape",
	"bad token",
	"missing field",
	"repeated field",
	"mutant:for_size ignores the size",
	"mutant:swapped name bounds",
	"mutant:rename ignored",
	"mutant:first candidate of the right size",
])

## Each unknown key is resolved with one for_size lookup and skipped.
skipping = Bench.workload({
	name: "skip unknown keys",
	cases: [64, 128, 256, 512, 1024, 2048, 4096],
	setup: |n| List.repeat(["delta", "v"], n).join_map(|x| x).concat(["alpha", "1", "beta_gamma", "b", "c", "c"]),
	run: |tokens| {
		decoded : Try({ value : Rec, rest : RecordFormat.State }, _)
		decoded = decode(Exact, tokens)
		decoded.is_ok()
	},
	max_growth: Linear,
})

target = Star.suite([property, skipping])
