app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

## `Encoding.HttpHeader.parse` and `Encoding.HttpHeader.parser_for` into a
## record, a `Str` and a `U64`, against an independent header model:
##
## * The text is a sequence of CRLF-terminated lines; an empty line or the end
##   of the text ends the headers, and nothing after an empty line is read.
## * Every line before that must contain a colon, otherwise `BadHeader`. The
##   name is everything before the first colon, unchanged, and matches a field
##   whose underscores become dashes, ignoring ASCII case. The value is the
##   rest of the line with surrounding spaces and tabs (RFC 9110 `OWS`)
##   removed; any other whitespace, such as a vertical tab, form feed,
##   no-break space, U+0085, U+2028 or a CR or LF not forming a CRLF, is part
##   of the value. Lines with other names are skipped.
## * A `U64` value is a decimal digit string within range, otherwise
##   `BadHeader`. After the scan a field never seen is
##   `MissingHeader(<dashed name>)`.
## * Parsing a `Str` reads the whole first line, trimmed; parsing a `U64`
##   reads the first line as a number.
Line : { name : U8, case : U64, value : List(U8), shape : U8, ws : U8 }

Input : { lines : List(Line), ending : U8, output : U8 }

Headers : { content_length : U64, host : Str, x_request_id : Str }

Expected(a) : [Value(a), Bad, Missing(List(Str)), Unspecified]

names : List(Str)
names = ["content-length", "host", "x-request-id", "content_length", "ab", "x-request-id-and-then-much-longer", "host ", "contentlength", ""]

## Uppercase the ASCII letters selected by the mask.
cased : Str, U64 -> Str
cased = |name, mask| {
	var $i = 0
	var $out = []
	for b in name.to_utf8() {
		lower = b >= 'a' and b <= 'z'
		flip = mask.shr_wrap($i % 64).bitwise_and(1) == 1
		$out = $out.append(if (lower and flip) b - 32 else b)
		$i = $i + 1
	}
	Str.from_utf8_lossy($out)
}

## Printable bytes for a value body; never whitespace or a line break.
body : List(U8) -> Str
body = |bytes| Str.from_utf8_lossy(bytes.map(|b| 0x21 + b % 94))

digit_text : U64 -> Str
digit_text = |n| n.to_str()

padding : U8 -> Str
padding = |n| match n % 4 {
	0 => ""
	1 => " "
	2 => "\t"
	_ => " \t "
}

## Whitespace that is not `OWS`, so it stays in a value: selected by the
## low nibble of `ws` (most selectors insert nothing).
other_space : U8 -> Str
other_space = |n| match n % 16 {
	8 => "\u(0B)"
	9 => "\u(0C)"
	10 => "\u(A0)"
	11 => "\u(85)"
	12 => "\u(2028)"
	13 => "\r"
	14 => "\n"
	_ => ""
}

## The value text of a line, before padding.
## When `ws` bits 6-7 are non-zero, emit non-`1*DIGIT` integer literals
## (`2_7`, `+1`, `0x1`, `1e2`, etc.) that RFC 9110 `U64` parsing must reject.
value_of : Line -> Str
value_of = |line| {
	n = line.case.shr_wrap(8)
	if (line.ws // 64) % 4 != 0 {
		non_digits = ["2_7", "+1", "-0", "0x1", "0X1", "0b1", "0o1", "1e2", "1E+2", "1 2"]
		idx = ((line.shape // 16) % 8).to_u64() + ((line.ws // 64) % 4).to_u64() * 3
		return non_digits.get(idx % non_digits.len()) ?? "2_7"
	}
	match (line.shape // 16) % 8 {
		0 => body(line.value)
		1 => digit_text(n)
		2 => "000${digit_text(n)}"
		3 => "18446744073709551616"
		4 => "${digit_text(n)}z"
		5 => "a\nb${body(line.value)}"
		6 => ""
		_ => "-${digit_text(n % 10 + 1)}"
	}
}

## One header line's text without its terminator. Shape bits pick padding,
## a missing colon, a space before the colon, or an empty line; `ws` puts
## non-`OWS` whitespace inside or outside the padding on either side.
line_text : Line -> Str
line_text = |line| {
	name = cased(names.get(line.name.to_u64() % names.len()) ?? "host", line.case)
	pad_left = padding(line.shape % 4)
	pad_right = padding((line.shape // 4) % 4)
	other = other_space(line.ws)
	core = match (line.ws // 16) % 4 {
		0 => "${pad_left}${other}${value_of(line)}${pad_right}"
		1 => "${pad_left}${value_of(line)}${other}${pad_right}"
		2 => "${other}${pad_left}${value_of(line)}${pad_right}"
		_ => "${pad_left}${value_of(line)}${pad_right}${other}"
	}
	match line.shape // 128 {
		0 => "${name}:${core}"
		_ =>
			match line.case % 4 {
				0 => ""
				1 => "${name}${core}"
				_ => "${name}:${core}"
			}
	}
}

text_of : Input -> Str
text_of = |input| {
	joined = Str.join_with(input.lines.map(line_text), "\r\n")
	match input.ending % 4 {
		0 => joined
		1 => "${joined}\r\n"
		2 => "${joined}\r\n\r\nhost: after the end\r\nno colon here"
		_ => "${joined}\r\n\r\n"
	}
}

## Lines up to the first empty line, split on CRLF only.
lines_of : Str -> List(Str)
lines_of = |text| {
	var $out = []
	var $rest = text.to_utf8()
	var $current = []
	var $i = 0
	while $i < $rest.len() {
		b = $rest.get($i) ?? 0
		if b == '\r' and $rest.get($i + 1) == Ok('\n') {
			if $current.is_empty() {
				return $out
			}
			$out = $out.append(Str.from_utf8_lossy($current))
			$current = []
			$i = $i + 2
		} else {
			$current = $current.append(b)
			$i = $i + 1
		}
	}
	if !$current.is_empty() {
		$out = $out.append(Str.from_utf8_lossy($current))
	}
	$out
}

is_blank : U8 -> Bool
is_blank = |b| b == ' ' or b == '\t'

## Whether the bytes hold whitespace that is not `OWS`: a vertical tab,
## form feed, no-break space, U+0085, U+2028, or a CR or LF outside a CRLF.
has_other_space : List(U8) -> Bool
has_other_space = |bytes| {
	var $i = 0
	while $i < bytes.len() {
		b = bytes.get($i) ?? 0
		next = bytes.get($i + 1) ?? 0
		if b == 0x0B or b == 0x0C {
			return True
		}
		if b == 0xC2 and (next == 0xA0 or next == 0x85) {
			return True
		}
		if b == 0xE2 and next == 0x80 and bytes.get($i + 2) == Ok(0xA8) {
			return True
		}
		if b == '\r' and next != '\n' {
			return True
		}
		if b == '\n' and ($i == 0 or bytes.get($i - 1) != Ok('\r')) {
			return True
		}
		$i = $i + 1
	}
	False
}

trim : List(U8) -> List(U8)
trim = |bytes| {
	var $start = 0
	while $start < bytes.len() and is_blank(bytes.get($start) ?? 0) {
		$start = $start + 1
	}
	var $end = bytes.len()
	while $end > $start and is_blank(bytes.get($end - 1) ?? 0) {
		$end = $end - 1
	}
	bytes.sublist({ start: $start, len: $end - $start })
}

ascii_lower : List(U8) -> List(U8)
ascii_lower = |bytes| bytes.map(|b| if (b >= 'A' and b <= 'Z') b + 32 else b)

## Decimal digits only, within U64.
u64_value : List(U8) -> Try(U64, {})
u64_value = |digits| {
	if digits.is_empty() or !digits.all(|b| b >= '0' and b <= '9') {
		return Err({})
	}
	var $n = 0.U64
	for b in digits {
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

## A colon-separated header line, or none when the line has no colon.
split : Str -> Try({ name : List(U8), value : List(U8) }, {})
split = |line| {
	bytes = line.to_utf8()
	match bytes.find_first_index(|b| b == ':') {
		Ok(at) => Ok({ name: bytes.take_first(at), value: trim(bytes.drop_first(at + 1)) })
		Err(_) => Err({})
	}
}

expected_headers : Str -> Expected(Headers)
expected_headers = |text| {
	var $length = []
	var $host = []
	var $id = []
	for line in lines_of(text) {
		match split(line) {
			Err(_) => return Bad
			Ok({ name, value }) => {
				key = ascii_lower(name)
				if key == "content-length".to_utf8() {
					match u64_value(value) {
						Ok(n) => {
							$length = $length.append(n)
						}
						Err(_) => return Bad
					}
				} else if key == "host".to_utf8() {
					$host = $host.append(Str.from_utf8_lossy(value))
				} else if key == "x-request-id".to_utf8() {
					$id = $id.append(Str.from_utf8_lossy(value))
				}
			}
		}
	}
	if $length.len() > 1 or $host.len() > 1 or $id.len() > 1 {
		return Unspecified
	}
	missing = [("content-length", $length.is_empty()), ("host", $host.is_empty()), ("x-request-id", $id.is_empty())].keep_if(|(_, absent)| absent).map(|(name, _)| name)
	match ($length, $host, $id) {
		([content_length], [host], [x_request_id]) => Value({ content_length, host, x_request_id })
		_ => Missing(missing)
	}
}

first_line : Str -> List(U8)
first_line = |text| {
	bytes = text.to_utf8()
	var $i = 0
	while $i + 1 < bytes.len() {
		if bytes.get($i) == Ok('\r') and bytes.get($i + 1) == Ok('\n') {
			return trim(bytes.take_first($i))
		}
		$i = $i + 1
	}
	trim(bytes)
}

Verdict : [Correct, WrongValue, AcceptedBad, WrongError, SpuriousError]

judge : Expected(a), Try(a, [BadHeader, MissingHeader(Str)]) -> Verdict where [a.is_eq : a, a -> Bool]
judge = |expected, actual| match (expected, actual) {
	(Unspecified, _) => Correct
	(Value(x), Ok(y)) => if (x == y) Correct else WrongValue
	(Value(_), Err(_)) => SpuriousError
	(_, Ok(_)) => AcceptedBad
	(Bad, Err(BadHeader)) => Correct
	(Missing(names_missing), Err(MissingHeader(name))) => if (names_missing.contains(name)) Correct else WrongError
	_ => WrongError
}

check! : Str, Str, Verdict => {}
check! = |what, text, verdict| {
	if verdict != Correct {
		crash "${what}: ${Str.inspect(verdict)} for ${Str.inspect(text)}"
	}
}

limit : U64 -> { calls : U64, bytes : U64 }
limit = |n| { calls: 2 * n + 16, bytes: 6 * n + 512 }

over : { calls : U64, bytes : U64 }, Star.Stats -> Bool
over = |l, stats| OraclePolicy.lss_violated(stats.allocs + stats.reallocs > l.calls or stats.requested_bytes > l.bytes)

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.lines.len() > 12 or input.lines.any(|l| l.value.len() > 32) {
		return Fuzz.reject
	}
	text = text_of(input)
	n = text.count_utf8_bytes()
	snapshot = List.from_iter(text.iter_utf8())
	match input.output % 3 {
		0 => {
			expected = expected_headers(text)
			parsed = Star.measure!("parse record", || Encoding.HttpHeader.parse(text))
			if over(limit(n), parsed.stats) {
				crash "header parsing exceeded its budget: ${Str.inspect(parsed.stats)}"
			}
			if text.to_utf8() != snapshot {
				crash "parsing changed its input"
			}
			check!("record", text, judge(expected, parsed.value))
			slice_owner = "X-Pad: 1\r\n${text}tail"
			slice_snap = slice_owner.to_utf8()
			sliced_text = (slice_owner.drop_first_bytes(10) ?? crash "http slice front").drop_last_bytes(4) ?? crash "http slice back"
			sliced_parsed : Try(Headers, _)
			sliced_parsed = Encoding.HttpHeader.parse(sliced_text)
			if sliced_parsed != parsed.value or slice_owner.to_utf8() != slice_snap {
				crash "record slice parse disagreed or mutated owner"
			}
			spare_text = Str.with_capacity(n + 32).concat(text)
			spare_parsed : Try(Headers, _)
			spare_parsed = Encoding.HttpHeader.parse(spare_text)
			if spare_parsed != parsed.value {
				crash "record spare parse disagreed"
			}
			parser = Encoding.HttpHeader.parser_for()
			again : Try(Headers, _)
			again = parser(text)
			if again != parsed.value {
				crash "parser_for disagrees with parse for ${Str.inspect(text)}"
			}
			Star.expect_no_leaks!(
				|| {
					leaked : Try(Headers, _)
					leaked = Encoding.HttpHeader.parse(text)
					leaked
				},
			)
			match expected {
				Value(found) => {
					Star.mark!("record value")
					if text.to_utf8().any(|b| b >= 'A' and b <= 'Z') {
						Star.mark!("caseless names")
					}
					if input.ending % 4 == 2 {
						Star.mark!("text after the blank line")
					}
					if judge(expected, Ok({ ..found, host: "${found.host} " })) != WrongValue {
						crash "an untrimmed value went undetected"
					}
					Star.mark!("mutant:untrimmed value")
					if has_other_space(found.host.to_utf8()) or has_other_space(found.x_request_id.to_utf8()) {
						Star.mark!("non-OWS whitespace kept")
					}
					if Str.trim(found.host) != found.host {
						# Str.trim also drops non-OWS whitespace at either end.
						if judge(expected, Ok({ ..found, host: Str.trim(found.host) })) != WrongValue {
							crash "trimming non-OWS whitespace went undetected"
						}
						Star.mark!("mutant:trim every whitespace")
					}
					if judge(expected, Err(MissingHeader("host"))) != SpuriousError {
						crash "a case-sensitive name match went undetected"
					}
					Star.mark!("mutant:case-sensitive names")
				}
				Bad => {
					Star.mark!("bad header")
					if has_other_space(text.to_utf8()) {
						Star.mark!("non-OWS whitespace in a bad header")
					}
					if judge(expected, Err(MissingHeader("host"))) != WrongError {
						crash "reporting a missing header instead of a bad one went undetected"
					}
					Star.mark!("mutant:skip lines without a colon")
				}
				Missing(missing) => {
					Star.mark!("missing header")
					if missing.len() > 1 {
						Star.mark!("several missing headers")
					}
					if judge(expected, Err(MissingHeader("content_length"))) != WrongError {
						crash "an undashed missing-header name went undetected"
					}
					Star.mark!("mutant:undashed missing name")
				}
				Unspecified => Star.mark!("repeated header")
			}
		}
		1 => {
			line = first_line(text)
			parsed = Star.measure!("parse string", || Encoding.HttpHeader.parse(text))
			if over(limit(n), parsed.stats) {
				crash "string header parsing exceeded its budget: ${Str.inspect(parsed.stats)}"
			}
			check!("string", text, judge(Value(Str.from_utf8_lossy(line)), parsed.value))
			Star.mark!("string output")
			if has_other_space(line) {
				Star.mark!("non-OWS whitespace in a string output")
			}
		}
		_ => {
			line = first_line(text)
			expected = match u64_value(line) {
				Ok(v) => Value(v)
				Err(_) => Bad
			}
			parsed = Star.measure!("parse number", || Encoding.HttpHeader.parse(text))
			if over(limit(n), parsed.stats) {
				crash "number header parsing exceeded its budget: ${Str.inspect(parsed.stats)}"
			}
			check!("number", text, judge(expected, parsed.value))
			match expected {
				Value(v) => {
					Star.mark!("number output")
					if judge(expected, Ok(v.plus_wrap(1))) != WrongValue {
						crash "an off-by-one number went undetected"
					}
					Star.mark!("mutant:wrong number")
				}
				_ => {
					Star.mark!("number output rejected")
					if has_other_space(line) {
						Star.mark!("non-OWS whitespace in a number output")
					}
					if judge(expected, Ok(0.U64)) != AcceptedBad {
						crash "accepting non-digit integer went undetected"
					}
					Star.mark!("mutant:roc integer literal accepted")
				}
			}
		}
	}
	Fuzz.keep
}

## `name` is a selector into `names`; `shape` packs padding (bits 0-3), the
## value form (bits 4-6) and a malformed line (bit 7).
ln : U8, U64, Str, U8 -> Line
ln = |name, case, value, shape| { name, case, value: value.to_utf8(), shape, ws: 0 }

## A line with non-`OWS` whitespace: `ws` packs the character (bits 0-3, see
## `other_space`) and its place around the padding (bits 4-5).
lnw : U8, U64, Str, U8, U8 -> Line
lnw = |name, case, value, shape, ws| { ..ln(name, case, value, shape), ws }

example : Str, List(Line), U8, U8 -> Fuzz.Example(Input)
example = |name, lines, ending, output| Fuzz.example({ name, revision: "1", make: || { lines, ending, output } })

complete : List(Line)
complete = [ln(0, 4200 * 256, "", 0x11), ln(1, 0, "example", 0x01), ln(2, 0, "abc", 0x05)]

property = Fuzz.target_with!({
	name: "heHttpHeader",
	generator: {
		lines: Fuzz.list({ name: Fuzz.u8, case: Fuzz.u64, value: Fuzz.list(Fuzz.u8, 8), shape: Fuzz.u8, ws: Fuzz.u8 }.Fuzz, 8),
		ending: Fuzz.u8,
		output: Fuzz.u8,
	}.Fuzz,
	examples: [
		example("all three headers", complete, 1, 0),
		example("upper case names", complete.map(|l| { ..l, case: l.case.bitwise_or(0xFF) }), 3, 0),
		example("upper case value", [ln(0, 4200 * 256, "", 0x11), ln(1, 0, "   ", 0x01), ln(2, 0, "abc", 0x05)], 1, 0),
		example("negative number output", [ln(8, 1 + 5 * 256, "", 0xF0)], 1, 2),
		example("headers then a blank line and junk", complete, 2, 0),
		example("unknown names are skipped", complete.concat([ln(3, 0, "x", 0), ln(4, 0, "y", 0), ln(5, 0, "z", 0), ln(6, 0, "w", 0), ln(7, 0, "v", 0)]), 0, 0),
		example("no headers", [], 0, 0),
		example("missing host", [ln(0, 7 * 256, "", 0x10), ln(2, 0, "id", 0)], 1, 0),
		example("line without a colon", complete.concat([ln(1, 1, "nope", 0x80)]), 1, 0),
		example("blank line hides the rest", [ln(1, 0, "a", 0), ln(1, 0, "", 0x80)].concat(complete), 1, 0),
		example("number with leading zeros", [ln(0, 12 * 256, "", 0x20), ln(1, 0, "h", 0), ln(2, 0, "i", 0)], 0, 0),
		example("number past U64", [ln(0, 0, "", 0x30), ln(1, 0, "h", 0), ln(2, 0, "i", 0)], 0, 0),
		example("number with a letter", [ln(0, 5 * 256, "", 0x40), ln(1, 0, "h", 0), ln(2, 0, "i", 0)], 0, 0),
		example("negative number", [ln(0, 5 * 256, "", 0x70), ln(1, 0, "h", 0), ln(2, 0, "i", 0)], 0, 0),
		example("bare line feed inside a value", [ln(0, 3 * 256, "", 0x10), ln(1, 0, "h", 0x50), ln(2, 0, "i", 0)], 0, 0),
		example("empty value", [ln(0, 3 * 256, "", 0x10), ln(1, 0, "", 0x6F), ln(2, 0, "i", 0)], 0, 0),
		example("repeated host", complete.concat([ln(1, 0, "again", 0)]), 1, 0),
		example("string output", [ln(1, 0, "value", 0x0F)], 0, 1),
		example("number output", [ln(8, 1 + 99 * 256, "", 0x90)], 1, 2),
		example("bare number output", [ln(0, 99 * 256, "", 0x80)], 1, 2),
		example("vertical tab inside the host padding", [complete.get(0) ?? crash "line", lnw(1, 0, "example", 0x05, 0x08), complete.get(2) ?? crash "line"], 1, 0),
		example("form feed after the host value", [complete.get(0) ?? crash "line", lnw(1, 0, "example", 0x05, 0x19), complete.get(2) ?? crash "line"], 1, 0),
		example("no-break space outside the host padding", [complete.get(0) ?? crash "line", lnw(1, 0, "example", 0x05, 0x2A), complete.get(2) ?? crash "line"], 1, 0),
		example("next line outside the host padding", [complete.get(0) ?? crash "line", lnw(1, 0, "example", 0x05, 0x3B), complete.get(2) ?? crash "line"], 1, 0),
		example("line separator inside the request id padding", [complete.get(0) ?? crash "line", complete.get(1) ?? crash "line", lnw(2, 0, "abc", 0x05, 0x0C)], 1, 0),
		example("lone carriage return after the host padding", [complete.get(0) ?? crash "line", lnw(1, 0, "example", 0x05, 0x3D), complete.get(2) ?? crash "line"], 1, 0),
		example("lone line feed before the host padding", [complete.get(0) ?? crash "line", lnw(1, 0, "example", 0x05, 0x2E), complete.get(2) ?? crash "line"], 1, 0),
		example("vertical tab in a number value", [lnw(0, 4200 * 256, "", 0x11, 0x08), complete.get(1) ?? crash "line", complete.get(2) ?? crash "line"], 1, 0),
		example("form feed after a number value", [lnw(0, 4200 * 256, "", 0x11, 0x19), complete.get(1) ?? crash "line", complete.get(2) ?? crash "line"], 1, 0),
		example("no-break space in a string output", [lnw(1, 0, "value", 0x0F, 0x3A)], 0, 1),
		example("line separator in a number output", [lnw(8, 1 + 99 * 256, "", 0x95, 0x1C)], 1, 2),
		example("23 and 24 byte values with colons", [ln(0, 4200 * 256, "", 0x11), ln(1, 0, "twenty-three-byte:value", 0x01), ln(2, 0, "twenty-four-byte:value!!", 0x01)], 1, 0),
		example("underscore in content-length (2_7)", [lnw(0, 0, "", 0x00, 0x40), ln(1, 0, "h", 0), ln(2, 0, "i", 0)], 1, 0),
		example("plus sign in content-length (+1)", [lnw(0, 0, "", 0x10, 0x40), ln(1, 0, "h", 0), ln(2, 0, "i", 0)], 1, 0),
		example("hex prefix in content-length (0x1)", [lnw(0, 0, "", 0x00, 0x80), ln(1, 0, "h", 0), ln(2, 0, "i", 0)], 1, 0),
		example("exponent in content-length (1e2)", [lnw(0, 0, "", 0x40, 0x80), ln(1, 0, "h", 0), ln(2, 0, "i", 0)], 1, 0),
		example("bare 2_7 number output", [lnw(0, 0, "", 0x80, 0x40)], 1, 2),
		example("bare +1 number output", [lnw(0, 0, "", 0x90, 0x40)], 1, 2),
		example("bare 0x1 number output", [lnw(0, 0, "", 0x80, 0x80)], 1, 2),
		example("bare 1e2 number output", [lnw(0, 0, "", 0xC0, 0x80)], 1, 2),
	],
	test!: |input| {
		utf8_nul = "content-length:7\r\nhost: café-🦆:8080 \r\nx-request-id:a\u(0000)b:c\r\n"
		res_utf8 : Try(Headers, _)
		res_utf8 = Encoding.HttpHeader.parse(utf8_nul)
		if res_utf8 != Ok({ content_length: 7, host: "café-🦆:8080", x_request_id: "a\u(0000)b:c" }) {
			crash "UTF-8/NUL/colon header parse failed: ${Str.inspect(res_utf8)}"
		}
		str_utf8 : Try(Str, _)
		str_utf8 = Encoding.HttpHeader.parse("  café-🦆:8080\u(0000)tail  ")
		if str_utf8 != Ok("café-🦆:8080\u(0000)tail") {
			crash "UTF-8/NUL/colon Str header parse failed: ${Str.inspect(str_utf8)}"
		}
		# Strict RFC 9110 `1*DIGIT` U64 rejection of Roc integer literal forms (#14054).
		for bad_tok in ["2_7", "+1", "-0", "-1", "0x1", "0X1", "0b1", "0B1", "0o1", "0O1", "1e2", "1E2", "1e+2", "1e-0", "1 2"] {
			bad_u64 : Try(U64, [BadHeader, MissingHeader(Str)])
			bad_u64 = Encoding.HttpHeader.parse(bad_tok)
			bad_rec : Try({ content_length : U64, host : Str }, [BadHeader, MissingHeader(Str)])
			bad_rec = Encoding.HttpHeader.parse("Content-Length: ${bad_tok}\r\nHost: x\r\n")
			bad_rec_missing : Try({ content_length : U64, host : Str }, [BadHeader, MissingHeader(Str)])
			bad_rec_missing = Encoding.HttpHeader.parse("Content-Length: ${bad_tok}")
			if bad_u64 != Err(BadHeader) or bad_rec != Err(BadHeader) or bad_rec_missing != Err(BadHeader) {
				crash "RFC 9110 U64 accepted non-digit integer ${Str.inspect(bad_tok)}: u64=${Str.inspect(bad_u64)}, rec=${Str.inspect(bad_rec)}, missing=${Str.inspect(bad_rec_missing)}"
			}
		}
		Star.mark!("rfc9110 non-digit integer rejected")
		test!(input)
	},
	show: Str.inspect,
}).with_goals(["parse record", "parse string", "parse number", "record value", "caseless names", "text after the blank line", "bad header", "missing header", "several missing headers", "repeated header", "string output", "number output", "number output rejected", "non-OWS whitespace kept", "non-OWS whitespace in a bad header", "non-OWS whitespace in a string output", "non-OWS whitespace in a number output", "rfc9110 non-digit integer rejected", "mutant:untrimmed value", "mutant:trim every whitespace", "mutant:case-sensitive names", "mutant:skip lines without a colon", "mutant:undashed missing name", "mutant:wrong number", "mutant:roc integer literal accepted"])

## Parsing time grows linearly with the number of skipped header lines.
skipped = Bench.workload({
	name: "skipped header lines",
	cases: [64, 128, 256, 512, 1024, 2048, 4096],
	setup: |count| List.repeat("x-unknown: value", count).concat(["content-length: 1", "host: h", "x-request-id: i"]) |> Str.join_with("\r\n"),
	run: |text| {
		parsed : Try(Headers, _)
		parsed = Encoding.HttpHeader.parse(text)
		parsed.is_ok()
	},
	max_growth: Linear,
})

target = Star.suite([property, skipped])
