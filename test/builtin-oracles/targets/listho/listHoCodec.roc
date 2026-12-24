app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe
import OraclePolicy

## List.encoder_for, List.decode and List.parser_for.
##
## A recording format writes one tape entry per container event and scalar,
## so the reference tape for a list is "list n", then "item" and the item's
## entries for each item in order, then "end". An item the format rejects
## stops the list: no later item reaches the format (a poisoned value
## crashes if it does), and the error comes back unchanged.
##
## List.decode hands the format's decode_list the items' own decoder; a byte
## reader with a count prefix gives the reference, including truncated input
## and the leftover source.
##
## JSON lists go through the compiler-provided parser_for and encoder_for:
## Json.to_str writes "[a,b]" with no spaces, and Json.parse accepts any
## JSON whitespace around items, rejects a trailing comma unless
## parse_trailing_commas is used, and round-trips nested lists and text.
Input : { keys : List(U8), b : List(U8), spaces : List(U8), fail : U8 }

Tape := [Tape].{
	encode_list_start : List(Str), U64 -> Try({ container : {}, rest : List(Str) }, [Rejected(U64)])
	encode_list_start = |state, count| Ok({ container: {}, rest: state.append("list ${count.to_str()}") })

	encode_list_item : {}, List(Str) -> Try({ container : {}, rest : List(Str) }, [Rejected(U64)])
	encode_list_item = |_, state| Ok({ container: {}, rest: state.append("item") })

	encode_list_end : {}, List(Str) -> Try(List(Str), [Rejected(U64)])
	encode_list_end = |_, state| Ok(state.append("end"))

	encode_u64 : U64, List(Str) -> Try(List(Str), [Rejected(U64)])
	encode_u64 = |value, state| {
		if value >= poisoned {
			crash "an item after a rejected one reached the format"
		}
		if value >= rejected {
			Err(Rejected(value))
		} else {
			Ok(state.append(value.to_str()))
		}
	}

	encode_str : Str, List(Str) -> Try(List(Str), [Rejected(U64)])
	encode_str = |value, state| Ok(state.append("str ${value}"))
}

rejected : U64
rejected = 1000

poisoned : U64
poisoned = 2000

## The tape a list of numbers must produce, built item by item.
tape : List(U64) -> List(Str)
tape = |values| {
	var $out = ["list ${values.len().to_str()}"]
	var $i = 0
	while $i < values.len() {
		$out = $out.append("item").append((values.get($i) ?? crash "tape index").to_str())
		$i = $i + 1
	}
	$out.append("end")
}

nested_tape : List(List(U64)) -> List(Str)
nested_tape = |groups| {
	var $out = ["list ${groups.len().to_str()}"]
	var $i = 0
	while $i < groups.len() {
		$out = $out.append("item").concat(tape(groups.get($i) ?? crash "nested index"))
		$i = $i + 1
	}
	$out.append("end")
}

encode_numbers : List(U64), List(Str) -> Try(List(Str), [Rejected(U64)])
encode_numbers = List.encoder_for(Tape.Tape)

encode_groups : List(List(U64)), List(Str) -> Try(List(Str), [Rejected(U64)])
encode_groups = List.encoder_for(Tape.Tape)

encode_texts : List(Str), List(Str) -> Try(List(Str), [Rejected(U64)])
encode_texts = List.encoder_for(Tape.Tape)

Reader := [Reader].{
	decode_list : Reader, List(U8), (List(U8), Reader -> (Try(U8, [Truncated]), List(U8))) -> (Try(List(U8), [Truncated]), List(U8))
	decode_list = |format, source, item| match source.get(0) {
		Err(_) => (Err(Truncated), source)
		Ok(count) => {
			var $rest = source.drop_first(1)
			var $out = []
			var $i = 0
			while $i < count.to_u64() {
				(next, after) = item($rest, format)
				match next {
					Ok(value) => {
						$out = $out.append(value)
						$rest = after
					}
					Err(e) => return (Err(e), after)
				}
				$i = $i + 1
			}
			(Ok($out), $rest)
		}
	}

	decode_u8 : Reader, List(U8) -> (Try(U8, [Truncated]), List(U8))
	decode_u8 = |_, source| match source.get(0) {
		Ok(byte) => (Ok(byte), source.drop_first(1))
		Err(_) => (Err(Truncated), source)
	}
}

## The reference reader: a count byte, then that many item bytes.
read : List(U8) -> (Try(List(U8), [Truncated]), List(U8))
read = |source| {
	count = (source.get(0) ?? 0).to_u64()
	if source.is_empty() {
		return (Err(Truncated), source)
	}
	var $out = []
	var $i = 1
	while $i <= count {
		match source.get($i) {
			Ok(byte) => {
				$out = $out.append(byte)
			}
			Err(_) => return (Err(Truncated), [])
		}
		$i = $i + 1
	}
	(Ok($out), copy_from(source, count + 1))
}

copy_from : List(U8), U64 -> List(U8)
copy_from = |source, start| {
	var $out = []
	var $i = start
	while $i < source.len() {
		$out = $out.append(source.get($i) ?? crash "copy index")
		$i = $i + 1
	}
	$out
}

decode_bytes : List(U8) -> (Try(List(U8), [Truncated]), List(U8))
decode_bytes = |source| List.decode(source, Reader.Reader)

## JSON whitespace chosen by the generator.
space : U8 -> Str
space = |k| match k % 5 {
	0 => ""
	1 => " "
	2 => "\n"
	3 => "\t"
	_ => "\r\n "
}

## JSON text for numbers with generated whitespace around each token.
json_numbers : List(U64), List(U8), Bool -> Str
json_numbers = |values, spaces, trailing| {
	pad = |i| space(spaces.get(i % (spaces.len() + 1)) ?? 0)
	var $out = "${pad(0)}["
	var $i = 0
	while $i < values.len() {
		if $i > 0 {
			$out = $out.concat(",")
		}
		$out = $out.concat(pad($i + 1)).concat((values.get($i) ?? crash "json index").to_str()).concat(pad($i + 2))
		$i = $i + 1
	}
	if trailing {
		$out = $out.concat(",")
	}
	$out.concat("]${pad(values.len() + 3)}")
}

compact : List(Str) -> Str
compact = |parts| {
	var $out = "["
	var $i = 0
	while $i < parts.len() {
		if $i > 0 {
			$out = $out.concat(",")
		}
		$out = $out.concat(parts.get($i) ?? crash "compact index")
		$i = $i + 1
	}
	$out.concat("]")
}

parse_numbers : Str -> Try(List(U64), [InvalidJson(Str)])
parse_numbers = |text| Json.parse(text)

parse_numbers_trailing : Str -> Try(List(U64), [InvalidJson(Str)])
parse_numbers_trailing = |text| Json.parse_trailing_commas(text)

parse_groups : Str -> Try(List(List(U64)), [InvalidJson(Str)])
parse_groups = |text| Json.parse(text)

parse_texts : Str -> Try(List(Str), [InvalidJson(Str)])
parse_texts = |text| Json.parse(text)

encoders! : Input => {}
encoders! = |{ keys, b, fail, .. }| {
	values = ListHoProbe.fresh(keys, ListHoProbe.u64)
	for shape in ListHoProbe.shapes {
		shaped_storage = ListHoProbe.owner(keys, ListHoProbe.u64, 0, shape)
		shaped_keep = ListHoProbe.alias(shaped_storage, shape)
		shaped_input = ListHoProbe.view(shaped_storage, shape)
		encoded = Star.measure!("encoder_for", || encode_numbers(shaped_input, ["start"]))
		if encoded.value != Ok(["start"].concat(tape(values))) {
			crash "List.encoder_for wrote the wrong tape for a ${ListHoProbe.name(shape)} list: ${Str.inspect(encoded.value)}"
		}
		if OraclePolicy.lss_violated(encoded.stats.allocs + encoded.stats.reallocs > 2 * keys.len() + 8 or encoded.stats.requested_bytes > 256 * keys.len() + 512) {
			crash "List.encoder_for exceeded its budget: ${Str.inspect(encoded.stats)}"
		}
		texts_storage = ListHoProbe.owner(keys, ListHoProbe.text, "", shape)
		texts_keep = ListHoProbe.alias(texts_storage, shape)
		texts_input = ListHoProbe.view(texts_storage, shape)
		written = encode_texts(texts_input, [])
		expected = ["list ${keys.len().to_str()}"].concat(ListHoProbe.fresh(keys, |k, i| ["item", "str ${ListHoProbe.text(k, i)}"]).join()).append("end")
		if written != Ok(expected) {
			crash "List.encoder_for wrote the wrong tape for a ${ListHoProbe.name(shape)} list of text"
		}
		if shaped_keep != ListHoProbe.snapshot(keys, ListHoProbe.u64, 0, shape) or texts_keep != ListHoProbe.snapshot(keys, ListHoProbe.text, "", shape) {
			crash "List.encoder_for changed a retained alias"
		}
	}
	groups = [values, ListHoProbe.fresh(b, ListHoProbe.u64), []]
	if encode_groups(groups, []) != Ok(nested_tape(groups)) {
		crash "List.encoder_for wrote the wrong tape for nested lists"
	}
	# The item at `at` is rejected; every later item is poisoned.
	if !keys.is_empty() {
		at = fail.to_u64() % keys.len()
		failing = ListHoProbe.fresh(keys, |k, i| if (i < at) k.to_u64() else if (i == at) rejected + k.to_u64() else poisoned + k.to_u64())
		if encode_numbers(failing, []) != Err(Rejected(rejected + (keys.get(at) ?? 0).to_u64())) {
			crash "List.encoder_for did not return the format's first error"
		}
		Star.mark!("rejected item")
	}
}

decoders! : Input => {}
decoders! = |{ keys, b, .. }| {
	# A count prefix, possibly larger than the bytes that follow.
	source = [b.len().to_u8_wrap()].concat(keys)
	for shape in ListHoProbe.shapes {
		shaped_storage = ListHoProbe.owner(source, |k, _| k, 0, shape)
		shaped_keep = ListHoProbe.alias(shaped_storage, shape)
		shaped_input = ListHoProbe.view(shaped_storage, shape)
		decoded = Star.measure!("decode", || decode_bytes(shaped_input))
		direct = Star.measure!("decode_list", || Reader.decode_list(Reader.Reader, ListHoProbe.fresh(source, |k, _| k), |s, f| U8.decode(s, f)))
		if decoded.value != read(source) {
			crash "List.decode disagreed with the reference reader on a ${ListHoProbe.name(shape)} source"
		}
		if OraclePolicy.lss_violated(decoded.stats.allocs + decoded.stats.reallocs > direct.stats.allocs + direct.stats.reallocs) {
			crash "List.decode requested more than the format's decode_list: ${Str.inspect(decoded.stats)}"
		}
		if shaped_keep != ListHoProbe.snapshot(source, |k, _| k, 0, shape) {
			crash "List.decode changed a retained alias"
		}
	}
	if b.len() > keys.len() {
		Star.mark!("truncated source")
	} else if b.len() < keys.len() {
		Star.mark!("leftover source")
	}
	nothing = copy_from(keys, keys.len())
	if decode_bytes(nothing) != (Err(Truncated), []) {
		crash "List.decode of an empty source did not report the format's error"
	}
}

json! : Input => {}
json! = |{ keys, b, spaces, .. }| {
	values = ListHoProbe.fresh(keys, ListHoProbe.u64)
	text = json_numbers(values, spaces, False)
	if parse_numbers(text) != Ok(values) {
		crash "Json.parse rejected or changed ${Str.inspect(text)}"
	}
	with_comma = json_numbers(values, spaces, True)
	if !values.is_empty() {
		if parse_numbers(with_comma).is_ok() {
			crash "Json.parse accepted a trailing comma in ${Str.inspect(with_comma)}"
		}
		if parse_numbers_trailing(with_comma) != Ok(values) {
			crash "Json.parse_trailing_commas rejected ${Str.inspect(with_comma)}"
		}
		Star.mark!("trailing comma")
	}
	for shape in ListHoProbe.shapes {
		shaped_storage = ListHoProbe.owner(keys, ListHoProbe.u64, 0, shape)
		shaped_keep = ListHoProbe.alias(shaped_storage, shape)
		shaped_input = ListHoProbe.view(shaped_storage, shape)
		if Json.to_str(shaped_input) != compact(ListHoProbe.fresh(keys, |k, _| k.to_str())) {
			crash "Json.to_str wrote the wrong text for a ${ListHoProbe.name(shape)} list"
		}
		if shaped_keep != ListHoProbe.snapshot(keys, ListHoProbe.u64, 0, shape) {
			crash "Json.to_str changed a retained alias"
		}
	}
	groups = [values, ListHoProbe.fresh(b, ListHoProbe.u64), []]
	written = Json.to_str(groups)
	if written != compact([compact(ListHoProbe.fresh(keys, |k, _| k.to_str())), compact(ListHoProbe.fresh(b, |k, _| k.to_str())), "[]"]) {
		crash "Json.to_str wrote the wrong text for nested lists"
	}
	if parse_groups(written) != Ok(groups) {
		crash "nested lists did not round-trip through JSON"
	}
	texts = ListHoProbe.fresh(keys, ListHoProbe.text)
	if parse_texts(Json.to_str(texts)) != Ok(texts) {
		crash "text lists did not round-trip through JSON"
	}
	digits = (keys.len() + 1).to_str()
	if parse_numbers("[${digits},,2]").is_ok() or parse_numbers("[${digits} 2]").is_ok() or parse_numbers("[${digits}").is_ok() {
		crash "Json.parse accepted a malformed list"
	}
}

witnesses! : Input => {}
witnesses! = |{ keys, .. }| {
	values = ListHoProbe.fresh(keys, ListHoProbe.u64)
	if values.len() >= 2 and values.get(0) != values.get(1) {
		swapped = tape(ListHoProbe.fresh(keys, |k, i| if (i == 0) (keys.get(1) ?? 0).to_u64() else if (i == 1) (keys.get(0) ?? 0).to_u64() else k.to_u64()))
		if swapped == tape(values) {
			crash "reordered items went undetected"
		}
		Star.mark!("mutant:reordered items")
	}
	if !values.is_empty() {
		# A count that ignores the items, or a missing item marker.
		if tape(values.drop_last(1)) == tape(values) {
			crash "a dropped item went undetected"
		}
		Star.mark!("mutant:dropped item")
		if compact(ListHoProbe.fresh(keys, |k, _| k.to_str())) == "[${Str.join_with(ListHoProbe.fresh(keys, |k, _| k.to_str()), ", ")}]" and values.len() > 1 {
			crash "a spaced JSON separator went undetected"
		}
		if values.len() > 1 {
			Star.mark!("mutant:spaced separator")
		}
	}
	if read([3, 1, 2].concat(copy_from(keys, keys.len()))) == (Ok([1, 2]), []) {
		crash "a decoder that stops early went undetected"
	}
	Star.mark!("mutant:short read")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys, b, spaces, .. } = input
	if keys.len() > 40 or b.len() > 40 or spaces.len() > 40 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| encoders!(input))
	Star.expect_no_leaks!(|| decoders!(input))
	Star.expect_no_leaks!(|| json!(input))
	if keys.is_empty() {
		Star.mark!("empty")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8), List(U8), List(U8), U8 -> Fuzz.Example(Input)
example = |name, keys, b, spaces, fail| Fuzz.example({ name, revision: "1", make: || { keys, b, spaces, fail } })

property = Fuzz.target_with!({
	name: "listHoCodec",
	generator: { keys: ListHoProbe.small, b: ListHoProbe.small, spaces: ListHoProbe.small, fail: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], [], [], 0),
		example("singleton", [7], [7], [1], 0),
		example("first rejected", [1, 2, 3], [4], [2, 3], 0),
		example("last rejected", [1, 2, 3], [4, 5, 6, 7], [4], 2),
		example("leftover", [1, 2, 3, 4, 5], [9, 9], [0, 1, 2, 3, 4], 1),
		example("long", ListHoProbe.ramp(40, 7), ListHoProbe.ramp(39, 3), ListHoProbe.ramp(40, 1), 39),
	],
}).with_goals([
	"empty",
	"rejected item",
	"truncated source",
	"leftover source",
	"trailing comma",
	"mutant:reordered items",
	"mutant:dropped item",
	"mutant:spaced separator",
	"mutant:short read",
])

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.workload({ name: "encoder_for tape", cases: ListHoProbe.sizes, setup: numbers, run: |xs| encode_numbers(xs, []), max_growth: Linear }),
	Bench.workload({ name: "Json.to_str", cases: ListHoProbe.sizes, setup: numbers, run: |xs| Json.to_str(xs), max_growth: Linear }),
	Bench.workload({ name: "Json.parse", cases: ListHoProbe.sizes, setup: |n| Json.to_str(numbers(n)), run: parse_numbers, max_growth: Linear }),
])
