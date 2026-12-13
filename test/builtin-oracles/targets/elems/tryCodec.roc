app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import TryProbe

## The compiler-derived `encoder_for` and `parser_for` of Bool, Try and Box,
## driven through roc-star's binary format.
##
## Each input carries values of those types next to a plain description
## made of bytes. `Fuzz.encode` runs the derived encoders; its output must
## equal bytes this file writes from the description alone, following the
## format's documented layout (Bool as marker 1 and a byte, a tag as marker
## 23 with its name and payload count, a list as marker 20 with its count,
## a Box as its payload). Typed examples reach the property only after the
## derived encoders wrote them and the derived parsers read them back, and
## saved examples are bytes written by this file, so the decoded values
## must match their descriptions.
Desc : { flags : List(U8), tries : List((U8, List(U8))), boxes : List(List(U8)), mixed : (U8, U8, List(U8)) }

Input : {
	flags : List(Bool),
	tries : List(Try(Str, List(Str))),
	boxes : List(Box(List(Str))),
	mixed : Try(Box(Bool), Try(Str, Bool)),
	desc : Desc,
}

odd : U8 -> Bool
odd = |b| b % 2 == 1

build : Desc -> Input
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
		desc: d,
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

byte : U8 -> List(U8)
byte = |b| [2, b]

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

bytes_list : List(U8) -> List(U8)
bytes_list = |xs| list(xs.map(byte))

desc_bytes : Desc -> List(U8)
desc_bytes = |d| {
	(k, b, s) = d.mixed
	record([
		field("boxes", list(d.boxes.map(bytes_list))),
		field("flags", bytes_list(d.flags)),
		field("mixed", tuple([byte(k), byte(b), bytes_list(s)])),
		field("tries", list(d.tries.map(|(v, sp)| tuple([byte(v), bytes_list(sp)])))),
	])
}

## The whole input, with record fields in name order.
input_bytes : Desc -> List(U8)
input_bytes = |d|
	record([
		field("boxes", boxes_bytes(d.boxes)),
		field("desc", desc_bytes(d)),
		field("flags", flags_bytes(d.flags)),
		field("mixed", mixed_bytes(d.mixed)),
		field("tries", tries_bytes(d.tries)),
	])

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
parsed : Input, Desc -> Failure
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

## Compare derived encodings with the bytes written from the description.
encoded : Input, Desc -> Failure
encoded = |input, d| {
	if Fuzz.encode(input.flags) != header.concat(flags_bytes(d.flags)) {
		return Flags
	}
	if Fuzz.encode(input.tries) != header.concat(tries_bytes(d.tries)) {
		return Tries
	}
	if Fuzz.encode(input.boxes) != header.concat(boxes_bytes(d.boxes)) {
		return Boxes
	}
	if Fuzz.encode(input.mixed) != header.concat(mixed_bytes(d.mixed)) {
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

check! : Input => {}
check! = |input| {
	d = input.desc
	reason = parsed(input, d)
	if reason != Correct {
		crash "a decoded value disagreed with its description: ${Str.inspect(reason)}"
	}
	enc = encoded(input, d)
	if enc != Correct {
		crash "a derived encoding disagreed with the documented layout: ${Str.inspect(enc)}"
	}
	if Fuzz.encode(input) != header.concat(input_bytes(d)) {
		crash "the derived encoding of the whole input disagreed with the documented layout"
	}
	Star.mark!("whole input")
	if !input.flags.is_empty() {
		if encoded({ ..input, flags: input.flags.map(Bool.not) }, d) != Flags or parsed({ ..input, flags: input.flags.map(Bool.not) }, d) != Flags {
			crash "a negated flag went undetected"
		}
		Star.mark!("mutant:negated flag")
	}
	if !input.tries.is_empty() {
		if encoded({ ..input, tries: input.tries.map(swap) }, d) != Tries or parsed({ ..input, tries: input.tries.map(swap) }, d) != Tries {
			crash "a swapped variant went undetected"
		}
		Star.mark!("mutant:swapped variant")
	}
	if !input.boxes.is_empty() {
		if encoded({ ..input, boxes: input.boxes.drop_last(1) }, d) != Boxes or parsed({ ..input, boxes: input.boxes.drop_last(1) }, d) != Boxes {
			crash "a dropped box went undetected"
		}
		Star.mark!("mutant:dropped box")
	}
	nested = match input.mixed {
		Ok(boxed) => Err(Err(Box.unbox(boxed)))
		Err(Ok(s)) => Err(Err(s.is_empty()))
		Err(Err(x)) => Ok(Box.box(x))
	}
	if encoded({ ..input, mixed: nested }, d) != Mixed or parsed({ ..input, mixed: nested }, d) != Mixed {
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
}

test! : Input => Fuzz.Outcome
test! = |input| {
	d = input.desc
	if d.flags.len() > 8 or d.tries.len() > 4 or d.boxes.len() > 3 or d.tries.any(|(_, s)| s.len() > 5) or d.boxes.any(|s| s.len() > 5) {
		return Fuzz.reject
	}
	check!(input)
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
examples =
	descs.map(|(name, d)| Fuzz.example({ name, revision: "1", make: || build(d) }))
		.concat(descs.map(|(name, d)| Fuzz.saved({ name: "${name} saved", revision: "1", bytes: header.concat(input_bytes(d)) })))

target = Fuzz.target_with!({
	name: "elemsTryCodec",
	examples,
	generator: Fuzz.map(desc_gen, build),
	test!,
	show: Str.inspect,
}).with_goals(["whole input", "Ok", "Err", "Ok(Box(Bool))", "Err(Ok(Str))", "Err(Err(Bool))", "both flags", "mutant:negated flag", "mutant:swapped variant", "mutant:dropped box", "mutant:wrong nesting"])
