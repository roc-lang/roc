app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TryProbe
import OraclePolicy

## The compiler-derived `encoder_for` and `parser_for` of Bool, Try and Box,
## driven through roc-star's binary format and JSON.
##
## Each input is a plain byte description `Desc` (no redundant derived fields).
## `build(d)` constructs the typed `Bool`, `Try`, and `Box` values:
## * `Fuzz.encode` runs the derived encoders; its output must equal bytes this
##   file writes from `Desc` alone, following the documented binary layout
##   (Bool as marker 1 and a byte, a tag as marker 23 with its name and payload
##   count, a list as marker 20 with its count, a Box as its payload).
## * `Json.parse` runs the derived `Bool.parser_for`, `Box.parser_for`, and
##   `Try.parser_for` on hand-written JSON built from `Desc` alone and on
##   `Json.to_str(built)`; `parsed` verifies the decoded values match `Desc`.
Desc : { flags : List(U8), tries : List((U8, List(U8))), boxes : List(List(U8)), mixed : (U8, U8, List(U8)) }

Input : Desc

## Recursive nominal inside structural values (#13429) and unannotated custom
## `to_inspect` via `Str.inspect` (#13732).
TryRec := [Leaf(U8), Branch(TryRec)].{
	is_eq : _
	to_hash : _
	encoder_for : _
	parser_for : _
}

TryShown := { tag : U8, flags : List(Bool) }.{
	is_eq : _
	to_inspect = |s| "TryShown(${s.tag.to_str()},${Str.inspect(s.flags.map(|_| 65))})"
}

Built : {
	flags : List(Bool),
	tries : List(Try(Str, List(Str))),
	boxes : List(Box(List(Str))),
	mixed : Try(Box(Bool), Try(Str, Bool)),
}

odd : U8 -> Bool
odd = |b| b % 2 == 1

build : Desc -> Built
build = |d| {
	(k, b, spec) = d.mixed
	{
		flags: d.flags.map(odd),
		tries: d.tries.map(|(v, spec2)| if (v % 2 == 0) Ok((TryProbe.text.make)(spec2)) else Err((TryProbe.words.make)(spec2))),
		boxes: d.boxes.map(|s| Box.box((TryProbe.words.make)(s))),
		mixed: match k % 3 {
			0 => Ok(Box.box(odd(b)))
			1 => Err(Ok((TryProbe.text.make)(spec)))
			_ => Err(Err(odd(b)))
		},
	}
}

desc_gen : Fuzz.Generator(Desc)
desc_gen = {
	flags: Fuzz.list(Fuzz.u8, 8),
	tries: Fuzz.list(Fuzz.map2(Fuzz.u8, TryProbe.spec_gen, |v, s| (v, s)), 4),
	boxes: Fuzz.list(TryProbe.spec_gen, 3),
	mixed: Fuzz.map2(Fuzz.map2(Fuzz.u8, Fuzz.u8, |k, b| (k, b)), TryProbe.spec_gen, |(k, b), s| (k, b, s)),
}.Fuzz

## The documented binary layout, written from scratch.
u64le : U64 -> List(U8)
u64le = |n| List.repeat(0.U8, 8).fold((n, []), |(rest, out), _| (rest // 256, out.append((rest % 256).to_u8_wrap()))).1

string : Str -> List(U8)
string = |s| [0].concat(u64le(s.count_utf8_bytes())).concat(s.to_utf8())

boolean : U8 -> List(U8)
boolean = |b| [1, b % 2]

## Hand-written JSON from `Desc` alone, without calling `encoder_for`.
json_bool : U8 -> Str
json_bool = |b| if (b % 2 == 1) "true" else "false"

json_list : List(Str) -> Str
json_list = |items| "[${Str.join_with(items, ",")}]"

json_words : List(U8) -> Str
json_words = |spec| json_list((TryProbe.words.ref)(spec).map(|w| "\"${w}\""))

json_text_of : List(U8) -> Str
json_text_of = |spec| "\"${Str.join_with((TryProbe.words.ref)(spec), "")}\""

json_of_desc : Desc -> Str
json_of_desc = |d| {
	(k, b, s) = d.mixed
	flags_json = json_list(d.flags.map(json_bool))
	tries_json = json_list(d.tries.map(|(v, sp)| if (v % 2 == 0) "{\"Ok\":${json_text_of(sp)}}" else "{\"Err\":${json_words(sp)}}"))
	boxes_json = json_list(d.boxes.map(json_words))
	mixed_json = match k % 3 {
		0 => "{\"Ok\":${json_bool(b)}}"
		1 => "{\"Err\":{\"Ok\":${json_text_of(s)}}}"
		_ => "{\"Err\":{\"Err\":${json_bool(b)}}}"
	}
	"{\"boxes\":${boxes_json},\"flags\":${flags_json},\"mixed\":${mixed_json},\"tries\":${tries_json}}"
}

counted : U8, List(List(U8)) -> List(U8)
counted = |marker, items| [marker].concat(u64le(items.len())).concat(items.fold([], |acc, x| acc.concat(x)))

list : List(List(U8)) -> List(U8)
list = |items| counted(20, items)

tuple : List(List(U8)) -> List(U8)
tuple = |items| counted(22, items)

tag : Str, List(List(U8)) -> List(U8)
tag = |name, payloads| [23].concat(u64le(name.count_utf8_bytes())).concat(name.to_utf8()).concat(u64le(payloads.len())).concat(payloads.fold([], |acc, x| acc.concat(x)))

field : Str, List(U8) -> List(U8)
field = |name, value| u64le(name.count_utf8_bytes()).concat(name.to_utf8()).concat(value)

record : List(List(U8)) -> List(U8)
record = |fields| counted(21, fields)

words : List(U8) -> List(U8)
words = |spec| list((TryProbe.words.ref)(spec).map(string))

text : List(U8) -> List(U8)
text = |spec| string(Str.join_with((TryProbe.words.ref)(spec), ""))

flags_bytes : List(U8) -> List(U8)
flags_bytes = |flags| list(flags.map(boolean))

tries_bytes : List((U8, List(U8))) -> List(U8)
tries_bytes = |tries| list(tries.map(|(v, s)| if (v % 2 == 0) tag("Ok", [text(s)]) else tag("Err", [words(s)])))

boxes_bytes : List(List(U8)) -> List(U8)
boxes_bytes = |boxes| list(boxes.map(words))

mixed_bytes : (U8, U8, List(U8)) -> List(U8)
mixed_bytes = |(k, b, s)|
	match k % 3 {
		0 => tag("Ok", [boolean(b)])
		1 => tag("Err", [tag("Ok", [text(s)])])
		_ => tag("Err", [tag("Err", [boolean(b)])])
	}

## Encode a `Built` value in the binary wire layout.

## The whole input, with record fields in name order.
input_bytes : Desc -> List(U8)
input_bytes = |d|
	record([
		field("boxes", boxes_bytes(d.boxes)),
		field("flags", flags_bytes(d.flags)),
		field("mixed", mixed_bytes(d.mixed)),
		field("tries", tries_bytes(d.tries)),
	])

encode_flags : List(Bool) -> List(U8)
encode_flags = |flags| list(flags.map(|b| boolean(if (b) 1 else 0)))

encode_tries : List(Try(Str, List(Str))) -> List(U8)
encode_tries = |tries|
	list(
		tries.map(
			|t| match t {
				Ok(s) => tag("Ok", [string(s)])
				Err(ws) => tag("Err", [list(ws.map(string))])
			},
		),
	)

encode_boxes : List(Box(List(Str))) -> List(U8)
encode_boxes = |boxes| list(boxes.map(|b| list(Box.unbox(b).map(string))))

encode_mixed : Try(Box(Bool), Try(Str, Bool)) -> List(U8)
encode_mixed = |m|
	match m {
		Ok(boxed) => tag("Ok", [boolean(bit(Box.unbox(boxed)))])
		Err(Ok(s)) => tag("Err", [tag("Ok", [string(s)])])
		Err(Err(x)) => tag("Err", [tag("Err", [boolean(bit(x))])])
	}

header : List(U8)
header = [82, 70, 90, 1, 1]

## Decoded values, read back without the derived codecs.
bit : Bool -> U8
bit = |x| if (x) 1 else 0

try_view : Try(Str, List(Str)) -> (U8, List(Str))
try_view = |t|
	match t {
		Ok(s) => (0, [s])
		Err(ws) => (1, ws)
	}

mixed_view : Try(Box(Bool), Try(Str, Bool)) -> (U8, U8, Str)
mixed_view = |m|
	match m {
		Ok(boxed) => (0, bit(Box.unbox(boxed)), "")
		Err(Ok(s)) => (1, 0, s)
		Err(Err(x)) => (2, bit(x), "")
	}

Failure : [Correct, Flags, Tries, Boxes, Mixed]

## Compare decoded values with their description.
parsed : Built, Desc -> Failure
parsed = |input, d| {
	if input.flags.map(bit) != d.flags.map(|b| b % 2) {
		return Flags
	}
	if input.tries.map(try_view) != d.tries.map(|(v, s)| if (v % 2 == 0) (0, [Str.join_with((TryProbe.words.ref)(s), "")]) else (1, (TryProbe.words.ref)(s))) {
		return Tries
	}
	if input.boxes.map(Box.unbox) != d.boxes.map(TryProbe.words.ref) {
		return Boxes
	}
	(k, b, s) = d.mixed
	expected = match k % 3 {
		0 => (0, b % 2, "")
		1 => (1, 0, Str.join_with((TryProbe.words.ref)(s), ""))
		_ => (2, b % 2, "")
	}
	if mixed_view(input.mixed) != expected {
		return Mixed
	}
	Correct
}

## Compare derived encodings with bytes written from the decoded values.
encoded : Built, Built -> Failure
encoded = |input, ref| {
	if Fuzz.encode(input.flags) != header.concat(encode_flags(ref.flags)) {
		return Flags
	}
	if Fuzz.encode(input.tries) != header.concat(encode_tries(ref.tries)) {
		return Tries
	}
	if Fuzz.encode(input.boxes) != header.concat(encode_boxes(ref.boxes)) {
		return Boxes
	}
	if Fuzz.encode(input.mixed) != header.concat(encode_mixed(ref.mixed)) {
		return Mixed
	}
	Correct
}

swap : Try(Str, List(Str)) -> Try(Str, List(Str))
swap = |t|
	match t {
		Ok(s) => Err([s])
		Err(ws) => Ok(Str.join_with(ws, ""))
	}

check! : Desc => {}
check! = |d| {
	input = build(d)
	enc = encoded(input, input)
	if enc != Correct {
		crash "a derived encoding disagreed with the documented layout: ${Str.inspect(enc)}"
	}
	encoded_all = Star.measure!("encode whole input", || Fuzz.encode(input))
	total_items = input.flags.len() + input.tries.len() + input.boxes.len() + 1
	encoded_len = encoded_all.value.len()
	if OraclePolicy.lss_violated(encoded_all.stats.allocs + encoded_all.stats.reallocs > 16 * total_items + 64 or encoded_all.stats.requested_bytes > 6 * encoded_len + 1024) {
		crash "derived encoder exceeded its budget: ${Str.inspect(encoded_all.stats)}"
	}
	if encoded_all.value != header.concat(input_bytes(d)) {
		crash "the derived encoding of the whole input disagreed with the documented layout"
	}
	Star.mark!("whole input")
	if parsed(input, d) != Correct {
		crash "built value disagreed with description"
	}
	json_hand : Try(Built, _)
	json_hand = Json.parse(json_of_desc(d))
	match json_hand {
		Ok(decoded_hand) => {
			verdict = parsed(decoded_hand, d)
			if verdict != Correct {
				crash "Json.parse on hand-written JSON disagreed with description: ${Str.inspect(verdict)}"
			}
		}
		Err(_) => crash "Json.parse rejected valid hand-written JSON"
	}
	json_rt : Try(Built, _)
	json_rt = Json.parse(Json.to_str(input))
	match json_rt {
		Ok(decoded_rt) => {
			verdict = parsed(decoded_rt, d)
			if verdict != Correct {
				crash "Json.parse(Json.to_str) disagreed with description: ${Str.inspect(verdict)}"
			}
		}
		Err(_) => crash "Json.parse rejected Json.to_str output"
	}
	Star.mark!("json roundtrip")
	if !input.flags.is_empty() {
		flipped = { ..input, flags: input.flags.map(Bool.not) }
		if encoded(flipped, input) != Flags or encoded(flipped, flipped) != Correct or parsed(flipped, d) != Flags {
			crash "a negated flag went undetected"
		}
		Star.mark!("mutant:negated flag")
	}
	if !input.tries.is_empty() {
		swapped = { ..input, tries: input.tries.map(swap) }
		if encoded(swapped, input) != Tries or encoded(swapped, swapped) != Correct or parsed(swapped, d) != Tries {
			crash "a swapped variant went undetected"
		}
		Star.mark!("mutant:swapped variant")
	}
	if !input.boxes.is_empty() {
		dropped = { ..input, boxes: input.boxes.drop_last(1) }
		if encoded(dropped, input) != Boxes or encoded(dropped, dropped) != Correct or parsed(dropped, d) != Boxes {
			crash "a dropped box went undetected"
		}
		Star.mark!("mutant:dropped box")
	}
	nested = match input.mixed {
		Ok(boxed) => Err(Err(Box.unbox(boxed)))
		Err(Ok(s)) => Err(Err(s.is_empty()))
		Err(Err(x)) => Ok(Box.box(x))
	}
	renested = { ..input, mixed: nested }
	if encoded(renested, input) != Mixed or encoded(renested, renested) != Correct or parsed(renested, d) != Mixed {
		crash "a value moved to another nesting level went undetected"
	}
	Star.mark!("mutant:wrong nesting")
	if input.tries.any(|t| t.is_ok()) {
		Star.mark!("Ok")
	}
	if input.tries.any(|t| t.is_err()) {
		Star.mark!("Err")
	}
	match input.mixed {
		Ok(_) => Star.mark!("Ok(Box(Bool))")
		Err(Ok(_)) => Star.mark!("Err(Ok(Str))")
		Err(Err(_)) => Star.mark!("Err(Err(Bool))")
	}
	if input.flags.any(|f| f) and input.flags.any(|f| !f) {
		Star.mark!("both flags")
	}

	# Structural values holding recursive nominal (#13429) and custom `to_inspect` (#13732).
	n_tag = d.flags.len().to_u8_wrap()
	tr0 = if (n_tag % 2 == 0) TryRec.Leaf(n_tag) else TryRec.Branch(TryRec.Leaf(n_tag))
	tr1 = TryRec.Branch(tr0)
	t_rec : Try({ node : TryRec }, [Alt(TryRec)])
	t_rec = if (n_tag % 2 == 0) Ok({ node: tr0 }) else Err(Alt(tr1))
	t_rec_back : Try(Try({ node : TryRec }, [Alt(TryRec)]), _)
	t_rec_back = Json.parse(Json.to_str(t_rec))
	if t_rec_back != Ok(t_rec) or t_rec == Err(Alt(tr0)) or Fuzz.encode(t_rec) != Fuzz.encode(t_rec) {
		crash "Try structural recursive nominal failed: ${Str.inspect(t_rec_back)}"
	}
	t_shown : Try(TryShown, U8)
	t_shown = Ok(TryShown.{ tag: n_tag, flags: [Bool.False] })
	shown = Str.inspect(t_shown)
	expected_shown = "Ok(TryShown(${n_tag.to_str()},[65.0]))"
	if !inspect_non_empty_ok(shown, expected_shown) or Str.inspect({ wrapped: t_shown }) == "{}" {
		crash "Try custom to_inspect disagreed: ${shown}, expected ${expected_shown}"
	}
	if inspect_non_empty_ok("{}", expected_shown) {
		crash "empty braces accepted for non-empty Try inspect"
	}
	Star.mark!("custom to_inspect")
	Star.mark!("structural recursive nominal eq")
	Star.mark!("mutant:inspect try as empty braces")
}

inspect_non_empty_ok : Str, Str -> Bool
inspect_non_empty_ok = |got, expected| got == expected and got != "{}"

test! : Input => Fuzz.Outcome
test! = |d| {
	if d.flags.len() > 8 or d.tries.len() > 4 or d.boxes.len() > 3 or d.tries.any(|(_, sp)| sp.len() > 8) or d.boxes.any(|sp| sp.len() > 8) or d.mixed.2.len() > 8 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| check!(d))
	# Malformed and truncated JSON inputs with partially decoded List(Str) / Box(List(Str)) / Try payloads must not leak.
	Star.expect_no_leaks!(
		|| {
			pad_tag = d.flags.len().to_str()
			bad_list1 : Try(List(Str), _)
			bad_list1 = Json.parse("[\"heap-string-exceeding-24-bytes-${pad_tag}\",\"second-heap-string-exceeding-24-bytes\",123]")
			bad_list2 : Try(List(Str), _)
			bad_list2 = Json.parse("[\"heap-string-exceeding-24-bytes-${pad_tag}\",\"\\uD800\"]")
			bad_list3 : Try(List(Str), _)
			bad_list3 = Json.parse("[\"heap-string-exceeding-24-bytes-${pad_tag}\"")
			bad_boxes : Try(List(Box(List(Str))), _)
			bad_boxes = Json.parse("[[\"heap-string-exceeding-24-bytes-${pad_tag}\"],[\"second-heap-string-over-24-bytes\",99]]")
			bad_tries : Try(List(Try(Str, List(Str))), _)
			bad_tries = Json.parse("[{\"Ok\":\"heap-string-exceeding-24-bytes-${pad_tag}\"},{\"Err\":[\"heap-string-over-24-bytes\",99]}]")
			if bad_list1.is_ok() or bad_list2.is_ok() or bad_list3.is_ok() or bad_boxes.is_ok() or bad_tries.is_ok() {
				crash "malformed or truncated codec input accepted"
			}
			{}
		},
	)
	Fuzz.keep
}

descs : List((Str, Desc))
descs = [
	("empty", { flags: [], tries: [], boxes: [], mixed: (0, 0, []) }),
	("one of each", { flags: [1], tries: [(0, [3])], boxes: [[5]], mixed: (1, 0, [7]) }),
	("heap payloads", { flags: [0, 1, 0], tries: [(1, [24, 39]), (0, [30, 31])], boxes: [[25, 0, 26], []], mixed: (1, 1, [33, 34]) }),
	("nested error", { flags: [255, 254], tries: [(1, []), (3, [0])], boxes: [], mixed: (2, 1, []) }),
	("boxed bool", { flags: [0], tries: [(2, [])], boxes: [[1], [2], [3]], mixed: (3, 1, [9]) }),
]

examples : List(Fuzz.Example(Input))
examples = descs.map(|(name, d)| Fuzz.example({ name, revision: "1", make: || d }))

property = Fuzz.target_with!({
	name: "elemsTryCodec",
	examples,
	generator: desc_gen,
	test!,
	show: Str.inspect,
}).with_goals(["whole input", "json roundtrip", "Ok", "Err", "Ok(Box(Bool))", "Err(Ok(Str))", "Err(Err(Bool))", "both flags", "custom to_inspect", "structural recursive nominal eq", "mutant:negated flag", "mutant:swapped variant", "mutant:dropped box", "mutant:wrong nesting", "mutant:inspect try as empty braces"])

target = Star.suite([
	property,
	Bench.workload({
		name: "encode List(Try(Str, List(Str)))",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.repeat(0.U64, n).map_with_index(|_, i| if (i % 2 == 0) Ok("ok-${i.to_str()}-heap-string-payload") else Err(["err-${i.to_str()}-heap-string-payload"])),
		run: Fuzz.encode,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "encode List(Box(List(Str)))",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.repeat(0.U64, n).map_with_index(|_, i| Box.box(["box-${i.to_str()}-heap-string-payload"])),
		run: Fuzz.encode,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "decode Json List(Box(List(Str)))",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| Json.to_str(List.repeat(0.U64, n).map_with_index(|_, i| Box.box(["box-${i.to_str()}-heap-string-payload"]))),
		run: |json_text| {
			json_parsed : Try(List(Box(List(Str))), _)
			json_parsed = Json.parse(json_text)
			json_parsed.map_ok(List.len) ?? 0
		},
		max_growth: Linear,
	}),
])
