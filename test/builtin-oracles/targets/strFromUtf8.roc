app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

## Checker for `Str.from_utf8` and `Str.from_utf8_lossy`.
##
## The body is composed from small typed pieces: ASCII runs that cross the
## validator's 16- and 32-byte blocks, valid scalars of every encoded width,
## and every class of malformation (invalid start runs, truncated, broken
## continuation, overlong, surrogate and out-of-range sequences). The same
## bytes are decoded three ways: as a list the caller keeps (shared), as
## uniquely owned copies, and as a seamless view into a parent that has
## continuation bytes on both sides and spare capacity after the view. Each
## result is compared with a numeric reference decoder that never calls the
## builtins: the exact first problem and its index, the exact valid string,
## and one U+FFFD per ill-formed sequence in lossy output.
Case : { offset : U64, body : List(U8), after : List(U8) }

Error : { problem : Str.Utf8Problem, index : U64 }

Strict : [Valid(List(U8)), Invalid(Error)]

Span : { start : U64, length : U64, valid : Bool }

Decoded : { strict : Strict, lossy : List(U8), spans : List(Span) }

Verdict : [Correct, WrongBytes, WrongStatus, WrongProblem, WrongOffset, WrongLossy]

Budget : { calls : U64, bytes : U64 }

byte : List(U8), U64 -> U8
byte = |bytes, i| bytes.get(i) ?? crash "UTF-8 reference read outside input"

continuation : U8 -> Bool
continuation = |b| 0x80 <= b and b < 0xC0

# Decode one sequence numerically. Strict decoding tests the announced
# length first, then the continuation bytes, then Unicode range limits.
# Lossy decoding consumes only the consecutive continuation bytes, and an
# invalid start byte swallows the run of bytes that cannot start anything.
unit : List(U8), U64 -> { length : U64, result : Try({}, Str.Utf8Problem) }
unit = |bytes, i| {
	lead = byte(bytes, i)
	if lead < 0x80 {
		return { length: 1, result: Ok({}) }
	}
	if continuation(lead) or lead >= 0xF8 {
		var $end = i + 1
		while $end < bytes.len() and (continuation(byte(bytes, $end)) or byte(bytes, $end) >= 0xF8) {
			$end = $end + 1
		}
		return { length: $end - i, result: Err(InvalidStartByte) }
	}
	{ width, modulo, minimum } = if lead < 0xE0 {
		{ width: 2.U64, modulo: 32.U32, minimum: 128.U32 }
	} else if lead < 0xF0 {
		{ width: 3, modulo: 16, minimum: 0x800 }
	} else {
		{ width: 4, modulo: 8, minimum: 0x10000 }
	}
	var $length = 1.U64
	var $scalar = lead.to_u32() % modulo
	while $length < width and i + $length < bytes.len() and continuation(byte(bytes, i + $length)) {
		$scalar = $scalar * 64 + byte(bytes, i + $length).to_u32() % 64
		$length = $length + 1
	}
	result = if bytes.len() - i < width {
		Err(UnexpectedEndOfSequence)
	} else if $length != width {
		Err(ExpectedContinuation)
	} else if $scalar < minimum {
		Err(OverlongEncoding)
	} else if $scalar >= 0xD800 and $scalar <= 0xDFFF {
		Err(EncodesSurrogateHalf)
	} else if $scalar > 0x10FFFF {
		Err(CodepointTooLarge)
	} else {
		Ok({})
	}
	{ length: $length, result }
}

## Lossy output from the reference's spans: the bytes of each well-formed
## sequence, and one U+FFFD per ill-formed sequence (or, for the mutant, per
## byte of it).
repair : List(U8), List(Span), Bool -> List(U8)
repair = |bytes, spans, per_byte| {
	var $out = List.with_capacity(bytes.len() + 8)
	for span in spans {
		if span.valid {
			$out = $out.concat(bytes.sublist({ start: span.start, len: span.length }))
		} else {
			repeat = if (per_byte) span.length else 1
			for _ in (0.U64).until(repeat) {
				$out = $out.append(0xEF).append(0xBF).append(0xBD)
			}
		}
	}
	$out
}

## Lossy output with one U+FFFD for each run of adjacent ill-formed
## sequences rather than for each sequence (the mutant).
merge_runs : List(U8), List(Span) -> List(U8)
merge_runs = |bytes, spans| {
	var $out = List.with_capacity(bytes.len() + 8)
	var $after_invalid = False
	for span in spans {
		if span.valid {
			$out = $out.concat(bytes.sublist({ start: span.start, len: span.length }))
		} else if !$after_invalid {
			$out = $out.append(0xEF).append(0xBF).append(0xBD)
		}
		$after_invalid = !span.valid
	}
	$out
}

## Two ill-formed sequences with nothing between them.
adjacent : List(Span) -> Bool
adjacent = |spans| spans.map_with_index(|span, i| !span.valid and i > 0 and !((spans.get(i - 1) ?? span).valid)).any(|b| b)

reference : List(U8) -> Decoded
reference = |bytes| {
	var $strict = Valid(bytes)
	var $spans = []
	var $i = 0.U64
	while $i < bytes.len() {
		{ length, result } = unit(bytes, $i)
		match result {
			Ok(_) => {
				$spans = $spans.append({ start: $i, length, valid: True })
			}
			Err(problem) => {
				match $strict {
					Valid(_) => {
						$strict = Invalid({ problem, index: $i })
					}
					Invalid(_) => {}
				}
				$spans = $spans.append({ start: $i, length, valid: False })
			}
		}
		$i = $i + length
	}
	{ strict: $strict, lossy: repair(bytes, $spans, False), spans: $spans }
}

check : Decoded, Strict, List(U8) -> Verdict
check = |expected, strict, lossy| {
	match (expected.strict, strict) {
		(Valid(a), Valid(b)) => if a != b {
			return WrongBytes
		}
		(Invalid(a), Invalid(b)) => {
			if a.index != b.index {
				return WrongOffset
			}
			if a.problem != b.problem {
				return WrongProblem
			}
		}
		_ => return WrongStatus
	}
	if (lossy == expected.lossy) Correct else WrongLossy
}

observe : Try(Str, [BadUtf8(Error)]) -> Strict
observe = |result| match result {
	Ok(text) => Valid(text.to_utf8())
	Err(BadUtf8(error)) => Invalid(error)
}

## Strict decoding borrows the bytes and shares their allocation on success
## (or copies at most 23 bytes into a small string), and a failure carries no
## string. Lossy decoding of valid bytes shares too; only a repaired string
## longer than the 23-byte small-string limit of the 64-bit smoke host needs
## one new buffer: the output plus one 8-byte reference count.
none : Budget
none = { calls: 0, bytes: 0 }

lossy_budget : Decoded -> Budget
lossy_budget = |expected| match expected.strict {
	Invalid(_) if expected.lossy.len() > 23 => { calls: 1, bytes: expected.lossy.len() + 8 }
	_ => none
}

over : Budget, Star.Stats -> [Within, ExcessCalls, ExcessBytes]
over = |limit, stats| {
	if stats.allocs + stats.reallocs > limit.calls {
		ExcessCalls
	} else if stats.requested_bytes > limit.bytes {
		ExcessBytes
	} else {
		Within
	}
}

check_budget : Str, Budget, Star.Stats -> {}
check_budget = |label, limit, stats| {
	if OraclePolicy.lss_violated(over(limit, stats) != Within) {
		crash "${label} exceeded ${Str.inspect(limit)} with ${Str.inspect(stats)}"
	}
}

copy : List(U8) -> List(U8)
copy = |bytes| bytes.fold(List.with_capacity(bytes.len()), |out, b| out.append(b))

# Each measured region holds only the call. Callers pass a list they keep
# (shared), or a fresh copy used by this call alone (unique).
strict! : Str, List(U8) => Try(Str, [BadUtf8(Error)])
strict! = |label, bytes| {
	{ value, stats } = Star.measure!("${label} strict", || Str.from_utf8(bytes))
	check_budget("${label} Str.from_utf8", none, stats)
	value
}

lossy! : Str, List(U8), Decoded => Str
lossy! = |label, bytes, expected| {
	{ value, stats } = Star.measure!("${label} lossy", || Str.from_utf8_lossy(bytes))
	check_budget("${label} Str.from_utf8_lossy", lossy_budget(expected), stats)
	value
}

verify : Str, Decoded, Try(Str, [BadUtf8(Error)]), Str -> List(U8)
verify = |label, expected, strict, lossy| {
	got = observe(strict)
	output = lossy.to_utf8()
	verdict = check(expected, got, output)
	if verdict != Correct {
		crash "${label} UTF-8 ${Str.inspect(verdict)} got ${Str.inspect({ got, output })}, expected ${Str.inspect(expected)}"
	}
	output
}

## A decoded string may share the source allocation. Growing it must copy
## rather than write into bytes the source (or its parent) still owns.
grow : Try(Str, [BadUtf8(Error)]), Str, List(U8) -> {}
grow = |strict, lossy, snapshot| {
	match strict {
		Ok(s) => {
			if s.concat("!").to_utf8() != snapshot.concat([0x21]) {
				crash "growing a decoded string produced the wrong contents"
			}
		}
		Err(_) => {}
	}
	if lossy.concat("!").count_utf8_bytes() != lossy.count_utf8_bytes() + 1 {
		crash "growing a repaired string produced the wrong length"
	}
}

## Continuation bytes before the view: a decoder that starts at the parent's
## first byte, or looks backward for a lead byte, sees an invalid start.
padding : U64 -> List(U8)
padding = |n| List.repeat(0, n).map_with_index(|_, i| 0x80 + (i % 0x40).to_u8_wrap())

boundaries : List(U64)
boundaries = [16, 32, 64]

## A sequence the input cuts short, followed by a byte that cannot continue
## it. The announced length is checked before the continuation bytes, so
## this is `UnexpectedEndOfSequence`, not `ExpectedContinuation`.
cut_before_non_continuation : List(U8), U64, Str.Utf8Problem -> Bool
cut_before_non_continuation = |bytes, index, problem|
	problem == UnexpectedEndOfSequence and index + 1 < bytes.len() and !continuation(byte(bytes, index + 1))

marks! : Case, Decoded => {}
marks! = |case, expected| {
	n = case.body.len()
	if n >= 32 {
		Star.mark!("tail ${(n % 16).to_str()}")
	}
	for span in expected.spans {
		for edge in boundaries {
			if span.valid and span.start < edge and edge < span.start + span.length {
				Star.mark!("scalar straddles ${edge.to_str()}")
			}
			if !span.valid and span.start < edge and edge <= span.start + span.length {
				Star.mark!("malformation reaches ${edge.to_str()}")
			}
		}
	}
	if case.offset > 0 and n > 0 {
		Star.mark!("offset view")
	}
	match expected.strict {
		Valid(_) => {
			if n == 0 {
				Star.mark!("empty")
			} else if n > 23 {
				Star.mark!("heap valid")
			} else {
				Star.mark!("inline valid")
			}
		}
		Invalid({ index, problem }) => {
			Star.mark!(Str.inspect(problem))
			if cut_before_non_continuation(case.body, index, problem) {
				Star.mark!("truncated before non-continuation")
			}
			first = expected.spans.keep_if(|span| span.start == index).first() ?? crash "error without a span"
			if index == 0 {
				Star.mark!("malformation at start")
			} else if index + first.length == n {
				Star.mark!("malformation at end")
			} else {
				Star.mark!("malformation in middle")
			}
			if expected.lossy.len() > 23 {
				Star.mark!("heap repair")
			}
			if adjacent(expected.spans) {
				Star.mark!("adjacent malformations")
			}
		}
	}
}

## Each realistic defect, applied to the observed results, must change the
## verdict on the same input that the real builtins pass.
mutants! : Case, List(U8), Decoded, List(U8), List(U8) => {}
mutants! = |case, snapshot, expected, output, parent| {
	match expected.strict {
		Valid(_) => {
			last = expected.spans.last() ?? { start: 0, length: 0, valid: True }
			if last.length > 0 {
				if check(expected, Valid(snapshot.drop_last(last.length)), output) != WrongBytes {
					crash "accepted a dropped final scalar"
				}
				if check(expected, Valid(snapshot), output.drop_last(last.length)) != WrongLossy {
					crash "accepted a dropped final lossy scalar"
				}
				Star.mark!("mutant:dropped last scalar")
			}
			if case.offset > 0 and !snapshot.is_empty() {
				# Decoding from the parent's start reads padding first.
				ignored = reference(parent.take_first(snapshot.len()))
				if check(expected, ignored.strict, ignored.lossy) != WrongStatus {
					crash "accepted a decode that ignored the view offset"
				}
				Star.mark!("mutant:ignored offset")
				if !case.after.is_empty() {
					written = parent.set(case.offset + snapshot.len(), 0x21) ?? crash "no byte after the view"
					if written == parent {
						crash "a write through a grown view went undetected"
					}
					Star.mark!("mutant:write through view")
				}
			}
		}
		Invalid({ index, problem }) => {
			if check(expected, Invalid({ index: index + 1, problem }), output) != WrongOffset {
				crash "accepted an error index one byte late"
			}
			Star.mark!("mutant:index off by one")
			other = if (problem == ExpectedContinuation) UnexpectedEndOfSequence else ExpectedContinuation
			if check(expected, Invalid({ index, problem: other }), output) != WrongProblem {
				crash "accepted the wrong problem"
			}
			Star.mark!("mutant:wrong problem")
			if cut_before_non_continuation(snapshot, index, problem) {
				# A validator that inspects the available bytes before the
				# announced length reports the non-continuation byte.
				if check(expected, Invalid({ index, problem: ExpectedContinuation }), output) != WrongProblem {
					crash "accepted continuation bytes checked before the sequence length"
				}
				Star.mark!("mutant:continuation before length")
			}
			accepted = check(expected, Valid(snapshot), output) == WrongStatus
			match problem {
				EncodesSurrogateHalf => {
					if !accepted {
						crash "accepted a surrogate"
					}
					Star.mark!("mutant:accept surrogate")
				}
				OverlongEncoding => {
					if !accepted {
						crash "accepted an overlong encoding"
					}
					Star.mark!("mutant:accept overlong")
				}
				CodepointTooLarge => {
					if !accepted {
						crash "accepted a scalar above U+10FFFF"
					}
					Star.mark!("mutant:accept too large")
				}
				UnexpectedEndOfSequence => {
					if case.after.len() >= 3 {
						# A validator that reads past the view completes the
						# truncated sequence with the parent's next bytes.
						past = reference(snapshot.concat(case.after))
						if check(expected, past.strict, past.lossy) == Correct {
							crash "accepted reading past the end of a view"
						}
						Star.mark!("mutant:read past view")
					}
				}
				_ => {}
			}
			if expected.spans.any(|span| !span.valid and span.length >= 2) {
				if check(expected, expected.strict, repair(snapshot, expected.spans, True)) != WrongLossy {
					crash "accepted one replacement per byte"
				}
				Star.mark!("mutant:replacement per byte")
			}
			if adjacent(expected.spans) {
				if check(expected, expected.strict, merge_runs(snapshot, expected.spans)) != WrongLossy {
					crash "accepted one replacement for adjacent malformations"
				}
				Star.mark!("mutant:merged replacements")
			}
		}
	}
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.offset > 40 or case.body.len() > 4096 or case.after.len() > 4 or !case.after.all(continuation) {
		return Fuzz.reject
	}
	snapshot = copy(case.body)
	expected = reference(snapshot)

	# The caller keeps the bytes: results share, and the source is unchanged.
	shared_strict = strict!("shared", case.body)
	shared_lossy = lossy!("shared", case.body, expected)
	output = verify("shared", expected, shared_strict, shared_lossy)
	grow(shared_strict, shared_lossy, snapshot)
	if case.body != snapshot {
		crash "decoding or growing a result changed the source bytes"
	}

	# A unique copy may become the string's own storage.
	unique_strict = strict!("unique", copy(snapshot))
	unique_lossy = lossy!("unique", copy(snapshot), expected)
	_ = verify("unique", expected, unique_strict, unique_lossy)
	grow(unique_strict, unique_lossy, snapshot)

	# A view with continuation bytes on both sides and spare capacity after.
	parent = padding(case.offset).concat(case.body).concat(case.after).reserve(31)
	parent_snapshot = copy(parent)
	view = parent.sublist({ start: case.offset, len: snapshot.len() })
	view_strict = strict!("view", view)
	view_lossy = lossy!("view", view, expected)
	_ = verify("view", expected, view_strict, view_lossy)
	# Exhaustive Utf8Problem.is_eq matrix over all 6 variants.
	problems : List(Str.Utf8Problem)
	problems = [
		InvalidStartByte,
		UnexpectedEndOfSequence,
		ExpectedContinuation,
		OverlongEncoding,
		EncodesSurrogateHalf,
		CodepointTooLarge,
	]
	var $pi = 0
	while $pi < problems.len() {
		var $pj = 0
		while $pj < problems.len() {
			p1 = problems.get($pi) ?? InvalidStartByte
			p2 = problems.get($pj) ?? InvalidStartByte
			if (p1 == p2) != ($pi == $pj) {
				crash "Utf8Problem.is_eq failed on (${Str.inspect(p1)}, ${Str.inspect(p2)})"
			}
			$pj = $pj + 1
		}
		$pi = $pi + 1
	}
	grow(view_strict, view_lossy, snapshot)
	if parent != parent_snapshot or view != snapshot {
		crash "decoding or growing a view changed its parent"
	}

	marks!(case, expected)
	mutants!(case, snapshot, expected, output, parent_snapshot)

	# An extra allocation in the measured operation must exceed the budget.
	extra = Star.measure!("extra allocation control", || (Str.from_utf8(case.body), List.repeat(snapshot.len().to_u8_wrap(), 1)))
	if extra.value.1.len() != 1 or over(none, extra.stats) != ExcessCalls {
		crash "an extra allocation went undetected"
	}
	Star.mark!("mutant:extra allocation")
	Fuzz.keep
}

## A scalar written in exactly `width` bytes (overlong when wider than it
## needs), independent of the decoder under test.
encode : U32, U64 -> List(U8)
encode = |cp, width| match width {
	1 => [cp.to_u8_wrap()]
	2 => [(0xC0 + (cp // 0x40) % 0x20).to_u8_wrap(), (0x80 + cp % 0x40).to_u8_wrap()]
	3 => [(0xE0 + (cp // 0x1000) % 0x10).to_u8_wrap(), (0x80 + (cp // 0x40) % 0x40).to_u8_wrap(), (0x80 + cp % 0x40).to_u8_wrap()]
	_ => [(0xF0 + (cp // 0x40000) % 0x08).to_u8_wrap(), (0x80 + (cp // 0x1000) % 0x40).to_u8_wrap(), (0x80 + (cp // 0x40) % 0x40).to_u8_wrap(), (0x80 + cp % 0x40).to_u8_wrap()]
}

ascii : U64, U64 -> List(U8)
ascii = |seed, len| List.repeat(0, len).map_with_index(|_, i| (0x20 + (seed + i) % 0x5F).to_u8_wrap())

smallest : U64 -> U64
smallest = |width| match width {
	2 => 0x80
	3 => 0x800
	_ => 0x10000
}

## A valid scalar that needs exactly `width` bytes.
scalar : U64, U64 -> U32
scalar = |width, n| match width {
	1 => (n % 0x80).to_u32_wrap()
	2 => (0x80 + n % 0x780).to_u32_wrap()
	3 => {
		cp = (0x800 + n % 0xF000).to_u32_wrap()
		if (cp >= 0xD800) cp + 0x800 else cp
	}
	_ => (0x10000 + n % 0x100000).to_u32_wrap()
}

## One typed piece of the body: class 0 is an ASCII run that can cross a
## block, 1-3 a valid scalar of 2-4 bytes, 4-9 one malformation of each
## class, and 10 a single arbitrary byte.
piece : U8, U64 -> List(U8)
piece = |class, n| {
	width = 2 + n % 3
	rest = n // 3
	match class {
		0 => ascii(rest, 1 + n % 70)
		1 | 2 | 3 => encode(scalar(class.to_u64() + 1, rest), class.to_u64() + 1)
		4 => List.repeat(0, 1 + n % 3).map_with_index(
			|_, i| {
				x = (rest + 7 * i) % 72
				if (x < 64) (0x80 + x).to_u8_wrap() else (0xF8 + x - 64).to_u8_wrap()
			},
		)
		5 => encode(scalar(width, rest), width).take_first(1 + rest % (width - 1))
		6 => encode((rest % smallest(width)).to_u32_wrap(), width)
		7 => encode((0xD800 + n % 0x800).to_u32_wrap(), 3)
		8 => encode((0x110000 + n % 0xF0000).to_u32_wrap(), 4)
		9 => {
			breakers : List(U8)
			breakers = [0x41, 0xC3, 0xE2, 0xF0, 0xFF]
			at = 1 + rest % (width - 1)
			breaker = breakers.get((rest // 3) % 5) ?? crash "breaker outside the sample"
			encode(scalar(width, rest), width).set(at, breaker) ?? crash "breaker outside the sequence"
		}
		_ => [n.to_u8_wrap()]
	}
}

generator : Fuzz.Generator(Case)
generator = {
	offset: Fuzz.u64_in(0, 40),
	body: Fuzz.map(Fuzz.list(Fuzz.map2(Fuzz.u8_in(0, 10), Fuzz.u64, piece), 48), List.join),
	after: Fuzz.list(Fuzz.u8_in(0x80, 0xBF), 4),
}.Fuzz

sample : U64, List(List(U8)) -> Case
sample = |offset, pieces| { offset, body: List.join(pieces), after: [0x82, 0xAC, 0x80] }

bird : List(U8)
bird = encode(0x1F426, 4)

malformations : List((Str, List(U8)))
malformations = [
	("invalid start", [0xFF]),
	("lone continuation", [0x80]),
	("invalid run", [0xFF, 0x80, 0xBF]),
	("five-byte lead", [0xF8, 0x88, 0x80, 0x80, 0x80]),
	("truncated two", [0xC3]),
	("truncated three", [0xE2, 0x82]),
	("truncated four", [0xF0, 0x9F, 0x90]),
	("broken continuation", [0xE2, 0x41, 0x80]),
	("lead as continuation", [0xF0, 0x9F, 0xC3, 0xA9]),
	("overlong two", [0xC0, 0x80]),
	("overlong C1", [0xC1, 0xBF]),
	("overlong three", [0xE0, 0x9F, 0xBF]),
	("overlong four", [0xF0, 0x8F, 0xBF, 0xBF]),
	("surrogate low end", [0xED, 0xA0, 0x80]),
	("surrogate high end", [0xED, 0xBF, 0xBF]),
	("too large F4", [0xF4, 0x90, 0x80, 0x80]),
	("too large F7", [0xF7, 0xBF, 0xBF, 0xBF]),
]

placed : List(Fuzz.Example(Case))
placed = List.join(
	malformations.map(
		|(name, bytes)| [
			Fuzz.example({ name: "${name} at start", revision: "1", make: || sample(0, [bytes, ascii(1, 5)]) }),
			Fuzz.example({ name: "${name} in middle", revision: "1", make: || sample(0, [ascii(2, 20), bytes, ascii(3, 20)]) }),
			Fuzz.example({ name: "${name} at end", revision: "1", make: || sample(0, [ascii(4, 20), bytes]) }),
		],
	),
)

## Every tail length after two 16-byte blocks, ending in a scalar that the
## final overlapping window must validate, and the same cut short.
tails : List(Fuzz.Example(Case))
tails = List.join(
	List.from_iter((0.U64).until(16)).map(
		|k| [
			Fuzz.example({ name: "tail ${k.to_str()} scalar", revision: "1", make: || sample(0, [ascii(k, 28 + k), bird]) }),
			Fuzz.example({ name: "tail ${k.to_str()} truncated", revision: "1", make: || sample(0, [ascii(k, 30 + k), [0xE2, 0x82]]) }),
		],
	),
)

## Scalars and malformations placed across each block edge.
edges : List(Fuzz.Example(Case))
edges = List.join(
	[13.U64, 14, 15, 29, 30, 31, 61, 62, 63].map(
		|k| [
			Fuzz.example({ name: "scalar across ${k.to_str()}", revision: "1", make: || sample(0, [ascii(k, k), bird, ascii(k, 40)]) }),
			Fuzz.example({ name: "surrogate across ${k.to_str()}", revision: "1", make: || sample(0, [ascii(k, k + 1), [0xED, 0xA0, 0x80], ascii(k, 40)]) }),
		],
	),
)

## Sequences cut short by the end of the input, then a byte that cannot
## continue them: ASCII, or a lead byte that starts a valid scalar.
cut : List(Fuzz.Example(Case))
cut = [
	("three before ASCII", [0xE2, 0x41]),
	("four before ASCII", [0xF0, 0x9F, 0x41]),
	("four before lead", [0xF0, 0xC3, 0xA9]),
].map(|(name, bytes)| Fuzz.example({ name: "truncated ${name}", revision: "1", make: || sample(0, [ascii(5, 20), bytes]) }))

## Ill-formed sequences back to back, then more after valid text: only the
## first is reported, and each is replaced on its own.
runs : List(Fuzz.Example(Case))
runs = [
	Fuzz.example({ name: "adjacent malformations", revision: "1", make: || sample(0, [ascii(8, 10), [0xE2, 0x82], [0xFF], ascii(9, 10), [0xC0, 0x80], [0xED, 0xA0, 0x80], ascii(10, 3)]) }),
	Fuzz.example({ name: "adjacent broken sequences", revision: "1", make: || sample(0, [[0xF0, 0x9F], [0xE2], [0xC3], ascii(11, 4), [0xF4, 0x90, 0x80, 0x80], [0x80]]) }),
]

## Views at offsets misaligned for 16-byte loads, with a truncated end that
## the parent's next bytes would complete.
views : List(Fuzz.Example(Case))
views = List.join(
	[1.U64, 3, 15, 16, 17, 40].map(
		|offset| [
			Fuzz.example({ name: "view at ${offset.to_str()}", revision: "1", make: || sample(offset, [encode(0xE9, 2), ascii(offset, 30), bird]) }),
			Fuzz.example({ name: "truncated view at ${offset.to_str()}", revision: "1", make: || sample(offset, [ascii(offset, 30), [0xE2]]) }),
		],
	),
)

property = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "empty", revision: "1", make: || sample(0, []) }),
		Fuzz.example({ name: "empty view", revision: "1", make: || sample(5, []) }),
		Fuzz.example({ name: "ascii", revision: "1", make: || sample(0, [[0x00, 0x7F]]) }),
		Fuzz.example({ name: "two-byte bounds", revision: "1", make: || sample(0, [encode(0x80, 2), encode(0x7FF, 2)]) }),
		Fuzz.example({ name: "three-byte bounds", revision: "1", make: || sample(0, [encode(0x800, 3), encode(0xD7FF, 3), encode(0xE000, 3), encode(0xFFFF, 3)]) }),
		Fuzz.example({ name: "four-byte bounds", revision: "1", make: || sample(0, [encode(0x10000, 4), encode(0x10FFFF, 4)]) }),
		Fuzz.example({ name: "inline limit", revision: "1", make: || sample(0, [ascii(0, 19), bird]) }),
		Fuzz.example({ name: "heap limit", revision: "1", make: || sample(0, [ascii(0, 20), bird]) }),
		Fuzz.example({ name: "short repair", revision: "1", make: || sample(0, [ascii(0, 19), [0xFF]]) }),
		Fuzz.example({ name: "long repair", revision: "1", make: || sample(0, [ascii(0, 21), [0xFF]]) }),
	]
		.concat(placed)
		.concat(tails)
		.concat(edges)
		.concat(cut)
		.concat(runs)
		.concat(views),
	name: "strFromUtf8",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(
	[
		"empty",
		"inline valid",
		"heap valid",
		"heap repair",
		"offset view",
		"InvalidStartByte",
		"UnexpectedEndOfSequence",
		"ExpectedContinuation",
		"OverlongEncoding",
		"EncodesSurrogateHalf",
		"CodepointTooLarge",
		"malformation at start",
		"malformation in middle",
		"malformation at end",
		"scalar straddles 16",
		"scalar straddles 32",
		"scalar straddles 64",
		"malformation reaches 16",
		"malformation reaches 32",
		"malformation reaches 64",
		"mutant:dropped last scalar",
		"mutant:ignored offset",
		"mutant:write through view",
		"mutant:index off by one",
		"mutant:wrong problem",
		"mutant:accept surrogate",
		"mutant:accept overlong",
		"mutant:accept too large",
		"mutant:read past view",
		"mutant:replacement per byte",
		"mutant:extra allocation",
		"truncated before non-continuation",
		"mutant:continuation before length",
		"adjacent malformations",
		"mutant:merged replacements",
	]
		.concat(List.from_iter((0.U64).until(16)).map(|k| "tail ${k.to_str()}")),
)

sizes : List(U64)
sizes = [1024, 4096, 16384, 65536, 262144]

target = Star.suite([
	property,
	Bench.workload({ name: "valid ascii", cases: sizes, setup: |n| ascii(0, n), run: |bytes| Str.from_utf8(bytes), max_growth: Linear }),
	Bench.workload({ name: "valid four-byte", cases: sizes, setup: |n| List.join(List.repeat(bird, n // 4)), run: |bytes| Str.from_utf8(bytes), max_growth: Linear }),
	Bench.workload({ name: "lossy repair", cases: sizes, setup: |n| List.join(List.repeat([0x61, 0xFF], n // 2)), run: |bytes| Str.from_utf8_lossy(bytes), max_growth: Linear }),
])
