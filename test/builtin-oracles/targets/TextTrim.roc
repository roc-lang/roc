import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
import TextProbe

TextTrim :: {}.{
	Side : [Both, Left, Right]

	# Match the UTF-8 bytes for Unicode White_Space and Roc's two extra
	# direction marks. No code point decoding or reverse iterator.
	space : List(U8), U64 -> U64
	space = |bytes, at| {
		first = bytes.get(at) ?? crash "no current byte"
		second = bytes.get(at + 1) ?? 0
		third = bytes.get(at + 2) ?? 0
		if first == 32 or (first >= 9 and first <= 13) {
			1
		} else if first == 0xc2 and (second == 0x85 or second == 0xa0) {
			2
		} else if first == 0xe1 and second == 0x9a and third == 0x80 {
			3
		} else if first == 0xe2 and second == 0x80 and ((third >= 0x80 and third <= 0x8a) or third == 0x8e or third == 0x8f or third == 0xa8 or third == 0xa9 or third == 0xaf) {
			3
		} else if first == 0xe2 and second == 0x81 and third == 0x9f {
			3
		} else if first == 0xe3 and second == 0x80 and third == 0x80 {
			3
		} else {
			0
		}
	}

	# Keep the first and last non-space bytes in one forward pass.
	reference : List(U8), Side -> List(U8)
	reference = |bytes, side| {
		var $first = bytes.len()
		var $end = 0.U64
		var $i = 0.U64
		while $i < bytes.len() {
			width = space(bytes, $i)
			if width == 0 {
				if $first > $i {
					$first = $i
				}
				$i = $i + 1
				$end = $i
			} else {
				$i = $i + width
			}
		}
		match side {
			Left => bytes.drop_first($first)
			Right => bytes.take_first($end)
			Both => bytes.take_first($end).drop_first($first)
		}
	}

	# Exercise every recognized character in one run, including all
	# six ASCII spaces, two direction marks and both line separators.
	whitespace : Str
	whitespace = TextProbe.utf8([
		9,
		10,
		11,
		12,
		13,
		32,
		0xc2,
		0x85,
		0xc2,
		0xa0,
		0xe1,
		0x9a,
		0x80,
		0xe2,
		0x80,
		0x80,
		0xe2,
		0x80,
		0x81,
		0xe2,
		0x80,
		0x82,
		0xe2,
		0x80,
		0x83,
		0xe2,
		0x80,
		0x84,
		0xe2,
		0x80,
		0x85,
		0xe2,
		0x80,
		0x86,
		0xe2,
		0x80,
		0x87,
		0xe2,
		0x80,
		0x88,
		0xe2,
		0x80,
		0x89,
		0xe2,
		0x80,
		0x8a,
		0xe2,
		0x80,
		0x8e,
		0xe2,
		0x80,
		0x8f,
		0xe2,
		0x80,
		0xa8,
		0xe2,
		0x80,
		0xa9,
		0xe2,
		0x80,
		0xaf,
		0xe2,
		0x81,
		0x9f,
		0xe3,
		0x80,
		0x80,
	])

	nbsp : Str
	nbsp = TextProbe.utf8([0xc2, 0xa0])

	examples : List(Fuzz.Example(Str))
	examples = [
		Fuzz.example({ name: "empty", revision: "1", make: || "" }),
		Fuzz.example({ name: "one space", revision: "1", make: || " " }),
		Fuzz.example({ name: "whitespace table", revision: "1", make: || whitespace }),
		Fuzz.example({ name: "both sides", revision: "1", make: || whitespace.concat("界 🦆").concat(whitespace) }),
		Fuzz.example({ name: "no break spaces", revision: "1", make: || nbsp.concat("a b").concat(nbsp) }),
		Fuzz.example({ name: "zero width space", revision: "1", make: || TextProbe.utf8([0xe2, 0x80, 0x8b]) }),
		Fuzz.example({ name: "byte order mark", revision: "1", make: || TextProbe.utf8([0xef, 0xbb, 0xbf]) }),
		Fuzz.example({ name: "interior ASCII", revision: "1", make: || "x y" }),
		Fuzz.example({ name: "embedded NUL", revision: "1", make: || " ".concat(TextProbe.nul).concat("\t") }),
		Fuzz.example({ name: "inline", revision: "1", make: || " ".concat(TextProbe.sample(21)).concat(" ") }),
		Fuzz.example({ name: "heap to inline", revision: "1", make: || " ".concat(TextProbe.sample(22)).concat(" ") }),
		Fuzz.example({ name: "leading only", revision: "1", make: || whitespace.concat(TextProbe.sample(80)) }),
		Fuzz.example({ name: "trailing only", revision: "1", make: || TextProbe.sample(80).concat(whitespace) }),
	]

	test! : Str, Side, (Str -> Str) => Fuzz.Outcome
	test! = |text, side, trim| {
		n = text.count_utf8_bytes()
		if n > 1024 {
			return Fuzz.reject
		}
		TextProbe.boundary!(n)
		before = TextProbe.bytes(text)
		expected = reference(before, side)
		{ value, stats } = Star.measure!("retained", || trim(text))
		TextProbe.control!(TextProbe.none, n, stats)
		TextProbe.check(expected, value)
		if side == Both and value != text.trim_start().trim_end() {
			crash "trim disagreed with trim_start then trim_end"
		}
		TextProbe.check(expected, trim(value))
		TextProbe.check(before, text)

		spare = Str.with_capacity(n + 64).concat(text)
		unique = Star.measure!("unique", || trim(spare))
		TextProbe.check_budget(TextProbe.none, unique.stats)
		TextProbe.check(expected, unique.value)

		{ owner, slice } = TextProbe.window(text)
		snapshot = TextProbe.bytes(owner)
		view = Star.measure!("slice", || trim(slice))
		TextProbe.check_budget(TextProbe.none, view.stats)
		TextProbe.check(expected, view.value)
		TextProbe.check(expected.append(33), view.value.concat("!"))
		TextProbe.check(snapshot, owner)
		for kind in TextProbe.shapes {
			{ value: tv, holder: th, holder_bytes: thb } = TextProbe.shape(text, kind)
			shaped = Star.measure!("shape", || trim(tv))
			TextProbe.check_budget(TextProbe.none, shaped.stats)
			TextProbe.check(expected, shaped.value)
			TextProbe.check(thb, th)
		}
		static_trimmed = "  \u(00a0)static-literal-body-longer-than-24-bytes\t  "
		static_core = "static-literal-body-longer-than-24-bytes"
		static_expected = match side {
			Left => "${static_core}\t  "
			Right => "  \u(00a0)${static_core}"
			Both => static_core
		}
		static_res = Star.measure!("static trim", || trim(static_trimmed))
		TextProbe.check_budget(TextProbe.none, static_res.stats)
		if static_res.value != static_expected {
			crash "trim disagreed on static literal"
		}

		if expected.len() >= 24 and n > expected.len() {
			Star.mark!("interior slice")
		}
		if n > 24 and expected.is_empty() {
			Star.mark!("all whitespace")
		}
		if n == 24 and expected.len() < 24 {
			Star.mark!("heap to inline")
		}

		if before == [0xc2, 0xa0, 97, 32, 98, 0xc2, 0xa0] {
			wrong = reference(before, if (side == Both) Left else Both)
			if TextProbe.content(expected, wrong) != Length {
				crash "wrong trim side went undetected"
			}
			Star.mark!("mutant:wrong side")
			if TextProbe.content(expected, before) != Length {
				crash "ASCII-only trim went undetected"
			}
			Star.mark!("mutant:ASCII only")
		}
		if before == [120, 32, 121] {
			if TextProbe.content(expected, [120, 121]) != Length {
				crash "interior whitespace removed"
			}
			Star.mark!("mutant:internal space")
		}
		if before == [0xe2, 0x80, 0x8b] {
			if TextProbe.content(expected, []) != Length {
				crash "zero width space incorrectly stripped"
			}
			Star.mark!("mutant:overtrim")
		}
		if n > 24 and expected.len() >= 24 and n > expected.len() {
			wrong = if (before.take_first(expected.len()) != expected) before.take_first(expected.len()) else before.drop_first(n - expected.len())
			if wrong != expected {
				if TextProbe.content(expected, wrong) != Bytes {
					crash "wrong offset into backing string"
				}
				Star.mark!("mutant:wrong offset")
			}
		}
		Fuzz.keep
	}

	target : Str, Side, (Str -> Str) -> Target
	target = |name, side, trim| {
		property = Fuzz.target_with!({
			name,
			examples,
			generator: TextProbe.text,
			test!: |text| test!(text, side, trim),
			show: Str.inspect,
		}).with_goals(TextProbe.goals.concat(["all whitespace", "heap to inline", "mutant:wrong side", "mutant:ASCII only", "mutant:internal space", "mutant:overtrim", "mutant:wrong offset"]))
		Star.suite([
			property,
			Bench.workload({ name: "all spaces", cases: TextProbe.sizes, setup: |n| " ".repeat(n), run: trim, max_growth: Linear }),
			Bench.workload({ name: "multibyte unicode spaces", cases: TextProbe.sizes, setup: |n| "\u(3000)".repeat(n), run: trim, max_growth: Linear }),
			Bench.workload({ name: "already trimmed", cases: TextProbe.sizes, setup: |n| "a".repeat(n), run: trim, max_growth: Constant }),
		])
	}
}
