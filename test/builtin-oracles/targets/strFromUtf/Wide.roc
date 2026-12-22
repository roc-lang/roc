import pf.Star
import Utf
import OraclePolicy

Wide :: {}.{
	# Shared property checks for the wide-UTF decoder targets. The UTF-16 and
	# UTF-32 decoders are passed in as a record, so one check covers both
	# encodings and every form: little-endian, big-endian and marker-led,
	# each strict and lossy.

	## A strict decode's error payload, as the builtin's own values.
	Reported(p) : [Accepted, Rejected({ problem : p, index : U64 })]

	## The six decoders of one encoding, with the oracle and encoder for it.
	Ops(e, eb, p) : {
		name : Str,
		le : List(U8) -> Try(Str, e),
		be : List(U8) -> Try(Str, e),
		le_lossy : List(U8) -> Str,
		be_lossy : List(U8) -> Str,
		bom : List(U8) -> Try(Str, eb),
		bom_lossy : List(U8) -> Try(Str, [MissingByteOrderMark]),
		observe : Try(Str, e) -> Utf.Strict,
		observe_bom : Try(Str, eb) -> [Missing, Got(Utf.Strict)],
		decode : List(U8), Bool -> Utf.Decoded,
		decode_bom : List(U8) -> Utf.Bom,
		encode : Str, Bool -> List(U8),
		marker : Bool -> List(U8),
		# The same offset reported as another problem this encoding can have.
		wrong : Utf.Problem -> Utf.Problem,
		# The payload of a strict decode's error, every problem value of this
		# encoding, the position in that list of the value the oracle's problem
		# names, and the builtin's `==` and `!=` on problem values.
		reported : Try(Str, e) -> Reported(p),
		variants : List(p),
		variant : Utf.Problem -> U64,
		eq : p, p -> Bool,
		ne : p, p -> Bool,
	}

	utf16 : Ops([BadUtf16({ problem : Str.Utf16Problem, index : U64 })], [BadUtf16({ problem : Str.Utf16Problem, index : U64 }), MissingByteOrderMark], Str.Utf16Problem)
	utf16 = {
		name: "utf16",
		le: Str.from_utf16_le,
		be: Str.from_utf16_be,
		le_lossy: Str.from_utf16_le_lossy,
		be_lossy: Str.from_utf16_be_lossy,
		bom: Str.from_utf16_bom,
		bom_lossy: Str.from_utf16_bom_lossy,
		observe: Utf.strict16,
		observe_bom: |result| match result {
			Ok(s) => Got(Valid(s.to_utf8()))
			Err(BadUtf16(bad)) => Got(Utf.strict16(Err(BadUtf16(bad))))
			Err(MissingByteOrderMark) => Missing
		},
		decode: Utf.decode16,
		decode_bom: Utf.bom16,
		encode: Utf.encode16,
		marker: Utf.bom16_bytes,
		wrong: |problem| match problem {
			UnpairedHigh(i) => UnpairedLow(i)
			UnpairedLow(i) => UnpairedHigh(i)
			EndOfSequence(i) => UnpairedHigh(i)
			_ => crash "not a UTF-16 problem"
		},
		reported: |result| match result {
			Ok(_) => Accepted
			Err(BadUtf16(bad)) => Rejected(bad)
		},
		variants: [UnpairedHighSurrogate, UnpairedLowSurrogate, UnexpectedEndOfSequence],
		variant: |problem| match problem {
			UnpairedHigh(_) => 0
			UnpairedLow(_) => 1
			EndOfSequence(_) => 2
			_ => crash "not a UTF-16 problem"
		},
		eq: |a, b| a == b,
		ne: |a, b| a != b,
	}

	utf32 : Ops([BadUtf32({ problem : Str.Utf32Problem, index : U64 })], [BadUtf32({ problem : Str.Utf32Problem, index : U64 }), MissingByteOrderMark], Str.Utf32Problem)
	utf32 = {
		name: "utf32",
		le: Str.from_utf32_le,
		be: Str.from_utf32_be,
		le_lossy: Str.from_utf32_le_lossy,
		be_lossy: Str.from_utf32_be_lossy,
		bom: Str.from_utf32_bom,
		bom_lossy: Str.from_utf32_bom_lossy,
		observe: Utf.strict32,
		observe_bom: |result| match result {
			Ok(s) => Got(Valid(s.to_utf8()))
			Err(BadUtf32(bad)) => Got(Utf.strict32(Err(BadUtf32(bad))))
			Err(MissingByteOrderMark) => Missing
		},
		decode: Utf.decode32,
		decode_bom: Utf.bom32,
		encode: Utf.encode32,
		marker: Utf.bom32_bytes,
		wrong: |problem| match problem {
			Surrogate(i) => TooLarge(i)
			TooLarge(i) => Surrogate(i)
			EndOfSequence(i) => TooLarge(i)
			_ => crash "not a UTF-32 problem"
		},
		reported: |result| match result {
			Ok(_) => Accepted
			Err(BadUtf32(bad)) => Rejected(bad)
		},
		variants: [CodePointTooLarge, SurrogateCodePoint, UnexpectedEndOfSequence],
		variant: |problem| match problem {
			TooLarge(_) => 0
			Surrogate(_) => 1
			EndOfSequence(_) => 2
			_ => crash "not a UTF-32 problem"
		},
		eq: |a, b| a == b,
		ne: |a, b| a != b,
	}

	# A decode that produces more than 23 bytes (the small-string limit on
	# the 64-bit smoke host) may make one allocation holding the output and
	# one 8-byte reference count. A failed or inline result needs none.
	over : U64, U64, Star.Stats -> [Within, ExcessCalls, ExcessBytes]
	over = |count, length, stats| {
		if stats.allocs + stats.reallocs > count {
			ExcessCalls
		} else if stats.requested_bytes > count * (length + 8) {
			ExcessBytes
		} else {
			Within
		}
	}

	check_allocs! : Str, Star.Stats, U64, U64 => {}
	check_allocs! = |label, stats, count, length| {
		if OraclePolicy.lss_violated(over(count, length, stats) != Within) {
			crash "${label} exceeded ${count.to_str()} allocations for ${length.to_str()} bytes: ${Str.inspect(stats)}"
		}
	}

	Verdict : [Correct, WrongStrict, WrongLossy]

	check : Utf.Decoded, Utf.Strict, List(U8) -> Verdict
	check = |expected, strict, lossy|
		if strict != Utf.expected_strict(expected) {
			WrongStrict
		} else if lossy != expected.bytes {
			WrongLossy
		} else {
			Correct
		}

	next_byte : Utf.Problem -> Utf.Problem
	next_byte = |problem| match problem {
		UnpairedHigh(i) => UnpairedHigh(i + 1)
		UnpairedLow(i) => UnpairedLow(i + 1)
		Surrogate(i) => Surrogate(i + 1)
		TooLarge(i) => TooLarge(i + 1)
		EndOfSequence(i) => EndOfSequence(i + 1)
		NoProblem => crash "no error offset to shift"
	}

	## The UTF-8 length of the last scalar of nonempty valid output.
	last_scalar : List(U8) -> U64
	last_scalar = |output| {
		var $width = 1
		while $width < output.len() and (output.get(output.len() - $width) ?? 0) // 0x40 == 2 {
			$width = $width + 1
		}
		$width
	}

	# Goals every wide-UTF target reaches. Encoding-specific goals, such as
	# "utf16 problem equal and unequal", are declared by the targets.
	goals : List(Str)
	goals = [
		"valid little endian",
		"valid big endian",
		"missing BOM",
		"leading BOM",
		"inline",
		"heap",
		"invalid unit",
		"offset view",
		"mutant:wrong-endian",
		"mutant:dropped-last-scalar",
		"mutant:error-offset",
		"mutant:wrong-problem",
		"mutant:accept-invalid",
		"mutant:lossy-dropped-scalar",
		"mutant:invent-marker",
		"mutant:keep-marker",
		"mutant:extra-allocation",
		"mutant:ignored-offset",
		"mutant:over-capacity",
		"mutant:problem-index",
		"mutant:problem-variant",
	]

	## Whether a reported payload is the problem value at position `want` of
	## `ops.variants`, at byte offset `at`, by the builtin's own comparisons:
	## `==` holds against exactly that value, `!=` against every other one, and
	## each is the negation of the other.
	matches : Ops(e, eb, p), { problem : p, index : U64 }, U64, U64 -> Bool
	matches = |ops, got, want, at| {
		var $agrees = got.index == at
		for k in (0.U64).until(ops.variants.len()) {
			value = ops.variants.get(k) ?? crash "variant index past the end"
			equal = (ops.eq)(got.problem, value)
			if equal != (k == want) or (ops.ne)(got.problem, value) == equal {
				$agrees = False
			}
		}
		$agrees
	}

	## The strict error compared with `==` and `!=` against the problem value
	## the oracle names (equal) and the encoding's other problem values
	## (unequal), with the reported offset. The same comparisons must reject
	## the payload with the offset one byte later, or with any other problem.
	check_problem! : Ops(e, eb, p), Utf.Decoded, Try(Str, e) => {}
	check_problem! = |ops, expected, result| match ((ops.reported)(result), Utf.offset(expected.problem)) {
		(Accepted, None) => {}
		(Rejected(got), At(at)) => {
			want = (ops.variant)(expected.problem)
			if !matches(ops, got, want, at) {
				crash "Str.from_${ops.name}: ${Str.inspect(got)} does not compare equal to the oracle's problem ${Str.inspect(expected.problem)} alone"
			}
			Star.mark!("${ops.name} problem equal and unequal")
			if matches(ops, { problem: got.problem, index: at + 1 }, want, at) {
				crash "accepted a problem one byte past its offset"
			}
			Star.mark!("mutant:problem-index")
			for k in (0.U64).until(ops.variants.len()) {
				if k != want {
					other = ops.variants.get(k) ?? crash "variant index past the end"
					if matches(ops, { problem: other, index: at }, want, at) {
						crash "accepted another problem at the right offset"
					}
				}
			}
			Star.mark!("mutant:problem-variant")
		}
		_ => crash "Str.from_${ops.name}: strict status disagrees with the oracle"
	}

	order_name : Bool -> Str
	order_name = |little| if (little) "le" else "be"

	strict_of : Ops(e, eb, p), Bool -> (List(U8) -> Try(Str, e))
	strict_of = |ops, little| if (little) ops.le else ops.be

	lossy_of : Ops(e, eb, p), Bool -> (List(U8) -> Str)
	lossy_of = |ops, little| if (little) ops.le_lossy else ops.be_lossy

	## One byte order: strict and lossy against the oracle, their allocations,
	## the same results from a uniquely owned copy, strict agreeing with lossy
	## on valid input, and the re-encoding round trip.
	check_order! : Ops(e, eb, p), List(U8), Bool => {}
	check_order! = |ops, bytes, little| {
		label = "Str.from_${ops.name}_${order_name(little)}"
		strict_decode = strict_of(ops, little)
		lossy_decode = lossy_of(ops, little)
		expected = (ops.decode)(bytes, little)
		count = Utf.strict_allocs(expected)
		lossy_count = Utf.allocs_for(expected.bytes)
		length = expected.bytes.len()
		strict = Star.measure!("strict", || strict_decode(bytes))
		lossy = Star.measure!("lossy", || lossy_decode(bytes))
		got = (ops.observe)(strict.value)
		output = lossy.value.to_utf8()
		verdict = check(expected, got, output)
		if verdict != Correct {
			crash "${label} ${Str.inspect(verdict)} got ${Str.inspect({ got, output })}, expected ${Str.inspect(expected)}"
		}
		check_problem!(ops, expected, strict.value)
		check_allocs!(label, strict.stats, count, length)
		check_allocs!("${label}_lossy", lossy.stats, lossy_count, length)

		# A uniquely owned copy of the input decodes the same way.
		owned = Utf.copy(bytes)
		owned_lossy = Utf.copy(bytes)
		unique = Star.measure!("unique strict", || strict_decode(owned))
		unique_lossy = Star.measure!("unique lossy", || lossy_decode(owned_lossy))
		if (ops.observe)(unique.value) != got or unique_lossy.value.to_utf8() != output {
			crash "${label} decoded a unique copy differently"
		}
		check_allocs!("${label} unique", unique.stats, count, length)
		check_allocs!("${label}_lossy unique", unique_lossy.stats, lossy_count, length)

		# The output is a new string: growing it leaves the input alone.
		if lossy.value.concat("!").to_utf8() != output.concat([0x21]) {
			crash "${label}: growing a decoded string produced the wrong contents"
		}

		if output.len() > 23 {
			Star.mark!("heap")
		} else if !output.is_empty() {
			Star.mark!("inline")
		}
		if expected.problem != NoProblem {
			Star.mark!("invalid unit")
			if check(expected, Invalid(next_byte(expected.problem)), output) != WrongStrict {
				crash "accepted an error offset one byte too late"
			}
			Star.mark!("mutant:error-offset")
			if check(expected, Invalid((ops.wrong)(expected.problem)), output) != WrongStrict {
				crash "accepted the wrong problem at the right offset"
			}
			Star.mark!("mutant:wrong-problem")
			if check(expected, Valid(output), output) != WrongStrict {
				crash "accepted invalid input as valid"
			}
			Star.mark!("mutant:accept-invalid")
			if check(expected, got, output.drop_last(last_scalar(output))) != WrongLossy {
				crash "accepted a lossy string without its last scalar"
			}
			Star.mark!("mutant:lossy-dropped-scalar")
		} else if !output.is_empty() {
			Star.mark!(if (little) "valid little endian" else "valid big endian")
			if check(expected, Valid(output.drop_last(last_scalar(output))), output) != WrongStrict {
				crash "accepted a strict string without its last scalar"
			}
			Star.mark!("mutant:dropped-last-scalar")
			swapped = Utf.expected_strict((ops.decode)(bytes, !little))
			if swapped != got {
				if check(expected, swapped, output) != WrongStrict {
					crash "accepted a decode in the wrong byte order"
				}
				Star.mark!("mutant:wrong-endian")
			}
		}

		# An extra allocation inside the measured decode exceeds the budget.
		extra = Star.measure!("extra allocation control", || (lossy_decode(bytes), List.repeat(length.to_u8_wrap(), 1)))
		if extra.value.1.len() != 1 or over(lossy_count, length, extra.stats) != ExcessCalls {
			crash "an extra allocation went undetected"
		}
		Star.mark!("mutant:extra-allocation")

		# A decode that reserves the input length instead of the exact output
		# exceeds the byte ceiling, even in a single allocation.
		if expected.problem == NoProblem and length > 23 and bytes.len() > length {
			reserved = Star.measure!("over-capacity control", || Str.with_capacity(bytes.len()))
			if over(count, length, reserved.stats) != ExcessBytes {
				crash "an over-capacity allocation went undetected"
			}
			Star.mark!("mutant:over-capacity")
		}

		match strict.value {
			Ok(s) => {
				if s != lossy.value {
					crash "${label}: lossy decode disagrees with strict decode on valid input"
				}
				if (ops.encode)(s, little) != bytes {
					crash "${label}: decoded string did not re-encode to the original bytes"
				}
			}
			Err(_) => {}
		}
	}

	check_marker : Utf.Bom, [Missing, Got(Utf.Strict)], Try(Str, [MissingByteOrderMark]) -> [Correct, MarkerStatus, WrongStrict, WrongLossy]
	check_marker = |expected, strict, lossy| match (expected, strict, lossy) {
		(MissingBom, Missing, Err(MissingByteOrderMark)) => Correct
		(HasBom(_, decoded), Got(result), Ok(text)) => check(decoded, result, text.to_utf8())
		_ => MarkerStatus
	}

	## The marker-led forms: a missing marker in both, otherwise the payload
	## after exactly one marker, with indices that count the marker.
	check_bom! : Ops(e, eb, p), List(U8) => {}
	check_bom! = |ops, bytes| {
		label = "Str.from_${ops.name}_bom"
		expected = (ops.decode_bom)(bytes)
		strict = Star.measure!("strict", || (ops.bom)(bytes))
		lossy = Star.measure!("lossy", || (ops.bom_lossy)(bytes))
		length = match expected {
			HasBom(_, decoded) => decoded.bytes.len()
			MissingBom => 0
		}
		check_allocs!(label, strict.stats, Utf.bom_allocs(expected, False), length)
		check_allocs!("${label}_lossy", lossy.stats, Utf.bom_allocs(expected, True), length)
		got = (ops.observe_bom)(strict.value)
		verdict = check_marker(expected, got, lossy.value)
		if verdict != Correct {
			crash "${label} ${Str.inspect(verdict)} got ${Str.inspect({ got, lossy: lossy.value })}, expected ${Str.inspect(expected)}"
		}
		match expected {
			MissingBom => {
				Star.mark!("missing BOM")
				if check_marker(expected, Got(Valid([])), Ok("")) != MarkerStatus {
					crash "accepted input without a marker"
				}
				Star.mark!("mutant:invent-marker")
			}
			HasBom(little, decoded) => {
				Star.mark!("leading BOM")
				if decoded.problem == NoProblem {
					kept = [0xEF, 0xBB, 0xBF].concat(decoded.bytes)
					if check_marker(expected, Got(Valid(kept)), lossy.value) != WrongStrict {
						crash "accepted unconsumed marker"
					}
					Star.mark!("mutant:keep-marker")
				}
				match strict.value {
					Ok(s) => {
						if Ok(s) != lossy.value {
							crash "${label}: lossy decode disagrees with strict decode on valid input"
						}
						if (ops.marker)(little).concat((ops.encode)(s, little)) != bytes {
							crash "${label}: marker plus decoded string did not re-encode to the original bytes"
						}
					}
					Err(_) => {}
				}
			}
		}
	}

	# Three bytes of padding put the view at an odd offset. 0xDCDC is a low
	# surrogate in either UTF-16 byte order and above U+10FFFF as the start
	# of either UTF-32 unit, so a decoder that ignores the offset fails at 0.
	# The same unit after the view would pair with a final high surrogate or
	# complete a partial unit if a decoder read past the view.
	pad : List(U8)
	pad = [0xDC, 0xDC, 0xDC]

	trap : List(U8)
	trap = [0xDC, 0xDC, 0xDC, 0xDC]

	## A seamless view of the same bytes inside a larger parent decodes
	## exactly like the list itself, and leaves the parent unchanged.
	check_view! : Ops(e, eb, p), List(U8) => {}
	check_view! = |ops, bytes| {
		parent = pad.concat(bytes).concat(trap)
		parent_snapshot = Utf.copy(parent)
		view = parent.sublist({ start: pad.len(), len: bytes.len() })
		for little in [Bool.True, Bool.False] {
			strict_decode = strict_of(ops, little)
			lossy_decode = lossy_of(ops, little)
			expected = (ops.decode)(bytes, little)
			strict = Star.measure!("view strict", || strict_decode(view))
			lossy = Star.measure!("view lossy", || lossy_decode(view))
			output = lossy.value.to_utf8()
			if check(expected, (ops.observe)(strict.value), output) != Correct {
				crash "Str.from_${ops.name}_${order_name(little)} decoded a view differently from its bytes"
			}
			check_allocs!("view strict", strict.stats, Utf.strict_allocs(expected), expected.bytes.len())
			check_allocs!("view lossy", lossy.stats, Utf.allocs_for(expected.bytes), expected.bytes.len())
			if expected.problem == NoProblem and !bytes.is_empty() {
				ignored = (ops.decode)(parent.take_first(bytes.len()), little)
				if check(expected, Utf.expected_strict(ignored), ignored.bytes) != WrongStrict {
					crash "accepted a decode that ignored the view offset"
				}
				Star.mark!("mutant:ignored-offset")
			}
		}
		expected_bom = (ops.decode_bom)(bytes)
		bom_strict = (ops.observe_bom)((ops.bom)(view))
		if check_marker(expected_bom, bom_strict, (ops.bom_lossy)(view)) != Correct {
			crash "Str.from_${ops.name}_bom decoded a view differently from its bytes"
		}
		if parent != parent_snapshot {
			crash "decoding a view changed its parent"
		}
		if !bytes.is_empty() {
			Star.mark!("offset view")
		}
	}

	## Every decoder of one encoding on `bytes`: both byte orders (the same
	## bytes read either way), the marker-led forms, a view of the bytes, the
	## source left unchanged, and no leaks.
	check! : Ops(e, eb, p), List(U8) => {}
	check! = |ops, bytes| {
		snapshot = Utf.copy(bytes)
		check_order!(ops, bytes, Bool.True)
		check_order!(ops, bytes, Bool.False)
		check_bom!(ops, bytes)
		check_view!(ops, bytes)
		Star.expect_no_leaks!(|| sizes(ops, bytes))
		if snapshot != bytes {
			crash "wide-UTF decoding changed the source bytes"
		}
	}

	size : Try(Str, e) -> U64
	size = |result| match result {
		Ok(s) => s.count_utf8_bytes() + 1
		Err(_) => 0
	}

	## Every decoder through the same function values as the measured path.
	sizes : Ops(e, eb, p), List(U8) -> U64
	sizes = |ops, bytes| {
		strict = size((ops.le)(bytes)) + size((ops.be)(bytes)) + size((ops.bom)(bytes))
		lossy = (ops.le_lossy)(bytes).count_utf8_bytes() + (ops.be_lossy)(bytes).count_utf8_bytes() + size((ops.bom_lossy)(bytes))
		strict + lossy
	}
}
