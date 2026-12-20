app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit
import OraclePolicy

## Str's codec hooks route a string to the format's own method and return
## the format's answer unchanged: `Str.encode(s, fmt)` is
## `fmt.encode_str(s)`, `Str.decode(src, fmt)` is `fmt.decode_str(src)`,
## `Str.encoder_for(fmt)` is a function giving `encode_str(s, state)`, and
## `Str.parser_for(fmt)` is a function giving `fmt.parse_str(state)`. The
## formats here are a length-prefixed wire format with a known reference,
## so each answer is checked against bytes, and against the format method
## called directly on the same arguments, including the allocations it
## makes: the hooks add no work of their own.
encode : Str, Direct -> Try(List(U8), [TooLong])
encode = |value, format| Str.encode(value, format)

decode : List(U8), Direct -> (Try(Str, [Truncated, BadUtf8]), List(U8))
decode = |source, format| Str.decode(source, format)

encoder : Wire -> (Str, List(U8) -> Try(List(U8), [TooLong]))
encoder = |format| Str.encoder_for(format)

parser : Wire -> (List(U8) -> Try({ value : Str, rest : List(U8) }, [Truncated, BadUtf8]))
parser = |format| Str.parser_for(format)

## Two-byte big-endian length prefix, then the bytes. Strings over 65535 bytes do not fit.
put : List(U8), List(U8) -> Try(List(U8), [TooLong])
put = |out, bytes|
	if bytes.len() > 65535 {
		Err(TooLong)
	} else {
		hi = (bytes.len() // 256).to_u8_wrap()
		lo = (bytes.len() % 256).to_u8_wrap()
		Ok(out.append(hi).append(lo).concat(bytes))
	}

take : List(U8) -> Try({ value : Str, rest : List(U8) }, [Truncated, BadUtf8])
take = |input| match input {
	[hi, lo, .. as body] => {
		n = hi.to_u64() * 256 + lo.to_u64()
		if body.len() < n {
			Err(Truncated)
		} else {
			match Str.from_utf8(body.take_first(n)) {
				Ok(value) => Ok({ value, rest: body.drop_first(n) })
				Err(_) => Err(BadUtf8)
			}
		}
	}
	_ => Err(Truncated)
}

Wire := [Tag].{
	encode_str : Str, List(U8) -> Try(List(U8), [TooLong])
	encode_str = |value, out| put(out, value.to_utf8())

	parse_str : Wire, List(U8) -> Try({ value : Str, rest : List(U8) }, [Truncated, BadUtf8])
	parse_str = |_, input| take(input)
}

Direct := [D].{
	encode_str : Direct, Str -> Try(List(U8), [TooLong])
	encode_str = |_, value| put([], value.to_utf8())

	decode_str : Direct, List(U8) -> (Try(Str, [Truncated, BadUtf8]), List(U8))
	decode_str = |_, source| match take(source) {
		Ok({ value, rest }) => (Ok(value), rest)
		Err(problem) => (Err(problem), source)
	}
}

Input : { text : List(U8), prefix : List(U8), junk : List(U8), damage : U8, at : U8, shape : U8 }

Damage : [Intact, Cut, BadLength, BadByte]

damage_of : U8 -> Damage
damage_of = |code| match code % 6 {
	0 | 1 | 2 => Intact
	3 => Cut
	4 => BadLength
	_ => BadByte
}

## The reference encoding.
wire_model : List(U8), List(U8) -> Try(List(U8), [TooLong])
wire_model = |prefix, bytes|
	if bytes.len() > 65535 {
		Err(TooLong)
	} else {
		hi = (bytes.len() // 256).to_u8_wrap()
		lo = (bytes.len() % 256).to_u8_wrap()
		Ok(prefix.append(hi).append(lo).concat(bytes))
	}

## Bytes to parse, and the reference answer for them.
source_for : List(U8), List(U8), Damage, U64 -> { source : List(U8), expected : Try({ value : List(U8), rest : List(U8) }, [Truncated, BadUtf8]) }
source_for = |bytes, junk, damage, at| {
	prefix_bytes = |n| [(n // 256).to_u8_wrap(), (n % 256).to_u8_wrap()]
	whole = prefix_bytes(bytes.len()).concat(bytes).concat(junk)
	match damage {
		Intact => { source: whole, expected: Ok({ value: bytes, rest: junk }) }
		Cut => {
			keep = at % (bytes.len() + 2)
			{ source: whole.take_first(keep), expected: Err(Truncated) }
		}
		BadLength => {
			# Claim more bytes than there are.
			claimed = bytes.len() + junk.len() + 1
			if claimed > 65535 {
				{ source: [], expected: Err(Truncated) }
			} else {
				{ source: prefix_bytes(claimed).concat(bytes).concat(junk), expected: Err(Truncated) }
			}
		}
		BadByte => {
			if bytes.is_empty() {
				{ source: whole, expected: Ok({ value: bytes, rest: junk }) }
			} else {
				index = at.to_u64() % bytes.len()
				broken = bytes.set(index, 0xFF) ?? crash "bad byte index"
				{ source: prefix_bytes(broken.len()).concat(broken).concat(junk), expected: Err(BadUtf8) }
			}
		}
	}
}

Answer : Try({ value : List(U8), rest : List(U8) }, [Truncated, BadUtf8])

as_bytes : Try({ value : Str, rest : List(U8) }, [Truncated, BadUtf8]) -> Answer
as_bytes = |result| result.map_ok(|{ value, rest }| { value: StrKit.bytes_of(value), rest })

Verdict : [Agrees, Differs, ExtraWork]

## The hook's answer against the reference, and its allocations against
## the format method's own on the same arguments.
verdict : a, a, Star.Stats, Star.Stats -> Verdict where [a.is_eq : a, a -> Bool]
verdict = |expected, got, hook, direct| {
	if got != expected {
		Differs
	} else if (
		hook.exit_live_allocs + direct.entry_live_allocs > direct.exit_live_allocs + hook.entry_live_allocs
		or OraclePolicy.lss_violated(hook.allocs + hook.reallocs > direct.allocs + direct.reallocs or hook.requested_bytes > direct.requested_bytes)
	) {
		ExtraWork
	} else {
		Agrees
	}
}

expect_agrees : Str, Verdict -> {}
expect_agrees = |what, outcome| if (outcome != Agrees) crash "${what}: ${Str.inspect(outcome)}" else {}

check_encode! : List(U8), List(U8), StrKit.Kind => {}
check_encode! = |bytes, prefix, kind| {
	expected = wire_model(prefix, bytes)
	{ value, held } = StrKit.shape(bytes, kind)
	direct = Star.measure!("format encode_str", || Wire.encode_str(value, prefix))
	enc = encoder(Wire.Tag)
	hooked = Star.measure!("encoder_for", || enc(value, prefix))
	expect_agrees("encoder_for of ${StrKit.kind_name(kind)} ${Str.inspect(bytes)} after ${Str.inspect(prefix)} gave ${Str.inspect(hooked.value)}", verdict(expected, hooked.value, hooked.stats, direct.stats))
	whole = Star.measure!("format encode_str, receiver", || Direct.D.encode_str(value))
	via = Star.measure!("encode", || encode(value, Direct.D))
	expect_agrees("encode of ${StrKit.kind_name(kind)} ${Str.inspect(bytes)} gave ${Str.inspect(via.value)}", verdict(wire_model([], bytes), via.value, via.stats, whole.stats))
	if !StrKit.holder_intact(held) or StrKit.bytes_of(value) != bytes {
		crash "encoding changed the string or its alias"
	}
	if expected == Err(TooLong) {
		Star.mark!("too long")
	} else if !prefix.is_empty() {
		Star.mark!("state kept")
		# Defective hooks: the state discarded, the string trimmed.
		if verdict(expected, wire_model([], bytes), hooked.stats, direct.stats) != Differs {
			crash "a discarded state went undetected"
		}
		Star.mark!("mutant:state discarded")
	}
	if bytes != StrKit.bytes_of(StrKit.utf8(bytes).trim()) and bytes.len() <= 65535 {
		if verdict(expected, wire_model(prefix, StrKit.bytes_of(StrKit.utf8(bytes).trim())), hooked.stats, direct.stats) != Differs {
			crash "a trimmed string went undetected"
		}
		Star.mark!("mutant:string trimmed")
	}
}

check_parse! : List(U8), List(U8), Damage, U64 => {}
check_parse! = |bytes, junk, damage, at| {
	{ source, expected } = source_for(bytes, junk, damage, at)
	direct = Star.measure!("format parse_str", || Wire.Tag.parse_str(source))
	par = parser(Wire.Tag)
	hooked = Star.measure!("parser_for", || par(source))
	got = as_bytes(hooked.value)
	expect_agrees("parser_for of ${Str.inspect(source)} gave ${Str.inspect(got)}, expected ${Str.inspect(expected)}", verdict(expected, got, hooked.stats, direct.stats))
	expected_pair = match expected {
		Ok({ value, rest }) => (Ok(value), rest)
		Err(problem) => (Err(problem), source)
	}
	whole = Star.measure!("format decode_str", || Direct.D.decode_str(source))
	via = Star.measure!("decode", || decode(source, Direct.D))
	(result, rest) = via.value
	got_pair = (result.map_ok(StrKit.bytes_of), rest)
	expect_agrees("decode of ${Str.inspect(source)} gave ${Str.inspect(got_pair)}", verdict(expected_pair, got_pair, via.stats, whole.stats))
	match expected {
		Ok({ value, rest: remaining }) => {
			Star.mark!("parsed")
			if !remaining.is_empty() {
				Star.mark!("rest kept")
				if verdict(expected, Ok({ value, rest: [] }), hooked.stats, direct.stats) != Differs {
					crash "a dropped rest went undetected"
				}
				Star.mark!("mutant:rest dropped")
				if verdict(expected_pair, (Ok(value), source), via.stats, whole.stats) != Differs {
					crash "an unconsumed source went undetected"
				}
				Star.mark!("mutant:source not consumed")
			}
			if !value.is_empty() {
				if verdict(expected, Ok({ value: [], rest: remaining }), hooked.stats, direct.stats) != Differs {
					crash "an empty value went undetected"
				}
				Star.mark!("mutant:empty value")
			}
		}
		Err(Truncated) => Star.mark!("truncated")
		Err(BadUtf8) => Star.mark!("bad utf8")
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	bytes = if (input.damage == 255 and input.at == 255) List.repeat('w', 65536) else input.text
	if bytes.len() > 70000 or input.prefix.len() > 64 or input.junk.len() > 64 or !StrKit.valid(bytes) {
		return Fuzz.reject
	}
	kind = StrKit.kind_of(input.shape)
	Star.mark!(StrKit.kind_name(kind))
	StrKit.boundary!(bytes.len())
	check_encode!(bytes, input.prefix, kind)
	# The wire format cannot hold longer strings, so they are only encoded.
	if bytes.len() <= 65535 {
		check_parse!(bytes, input.junk, damage_of(input.damage), input.at.to_u64())
		# Round trip through the hooks.
		par = parser(Wire.Tag)
		enc = encoder(Wire.Tag)
		back = enc(StrKit.utf8(bytes), []).map_ok(|wire| as_bytes(par(wire.concat(input.junk))))
		if back != Ok(Ok({ value: bytes, rest: input.junk })) {
			crash "round trip of ${Str.inspect(bytes)} gave ${Str.inspect(back)}"
		}
		Star.mark!("round trip")
	}
	StrKit.resource_controls!(StrKit.none, bytes.len())
	Fuzz.keep
}

ex : Str, List(U8), List(U8), List(U8), U8, U8, U8 -> Fuzz.Example(Input)
ex = |name, text, prefix, junk, damage, at, shape| Fuzz.example({ name, revision: "1", make: || { text, prefix, junk, damage, at, shape } })

long : List(U8)
long = "a heap string for the codec hooks".to_utf8()

property = Fuzz.target_with!({
	name: "strCodec",
	generator: { text: StrKit.text(16), prefix: Fuzz.list(Fuzz.u8, 8), junk: Fuzz.list(Fuzz.u8, 8), damage: Fuzz.u8, at: Fuzz.u8, shape: Fuzz.u8 }.Fuzz,
	examples: [
		ex("empty", [], [], [], 0, 0, 0),
		ex("short with state", "hi".to_utf8(), [7, 8], [1, 2], 0, 0, 0),
		ex("heap shapes", long, [9], [3], 0, 0, 1),
		ex("slice", long, [], [4, 5], 0, 0, 2),
		ex("shared", long, [1], [], 0, 0, 3),
		ex("shared slice", long, [2], [6], 0, 0, 4),
		ex("inline limit", List.repeat('i', 23), [], [], 0, 0, 0),
		ex("heap boundary", List.repeat('h', 24), [], [], 0, 0, 0),
		ex("longest", List.repeat('w', 255), [], [0], 0, 0, 1),
		ex("too long", [], [5], [], 255, 255, 2),
		ex("truncated", long, [], [1], 3, 9, 0),
		ex("length beyond input", "abc".to_utf8(), [], [1, 2], 4, 0, 0),
		ex("bad byte", "é and more".to_utf8(), [], [], 5, 1, 0),
		ex("padded", " padded\n".to_utf8(), [3], [], 0, 0, 0),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"too long",
		"state kept",
		"parsed",
		"rest kept",
		"truncated",
		"bad utf8",
		"round trip",
		"mutant:state discarded",
		"mutant:string trimmed",
		"mutant:rest dropped",
		"mutant:source not consumed",
		"mutant:empty value",
		"mutant:extra copy",
	]),
)

target = Star.suite([
	property,
	Bench.workload({ name: "encode", cases: StrKit.sizes, setup: |n| StrKit.sample(n), run: |value| encode(value, Direct.D), max_growth: Linear }),
	Bench.workload({ name: "parse", cases: StrKit.sizes, setup: |n| [(n // 256).to_u8_wrap(), (n % 256).to_u8_wrap()].concat(List.repeat('p', n)), run: |source| parser(Wire.Tag)(source), max_growth: Linear }),
])
