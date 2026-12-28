import pf.Arbitrary
import pf.Fuzz
import pf.Star
import OraclePolicy

TextProbe :: {}.{
	# Keep the legacy length and spare-capacity entropy for ordinary inputs.
	# Bound the entropy for one generated string before decoding it.
	text : Fuzz.Generator(Str)
	text = |input| {
		if input.len() <= 1026 {
			input.arbitrary_str()
		} else {
			{ value: chunk, state } = input.bytes(1026) ?? crash "bounded entropy"
			{ value, .. } = Arbitrary.new(chunk).arbitrary_str()
			{ value, state }
		}
	}

	sizes : List(U64)
	sizes = [256, 512, 1024, 2048, 4096, 8192, 16384, 32768]

	sample : U64 -> Str
	sample = |n| "x".repeat(n)

	utf8 : List(U8) -> Str
	utf8 = |units| Str.from_utf8(units) ?? crash "invalid UTF-8 fixture"

	# A new list, independent even if the string is an interior view.
	bytes : Str -> List(U8)
	bytes = |value| List.from_iter(value.iter_utf8())

	nul : Str
	nul = utf8([0])

	window : Str -> { owner : Str, slice : Str }
	window = |value| {
		left = "retained backing storage: "
		owner = left.concat(value).concat("!")
		rest = owner.drop_first_bytes(left.count_utf8_bytes()) ?? crash "bad leading cut"
		slice = rest.drop_last_bytes(1) ?? crash "bad trailing cut"
		{ owner, slice }
	}

	Shape : [Fresh, Spare, Slice, Shared, SharedSlice]

	shapes : List(Shape)
	shapes = [Fresh, Spare, Slice, Shared, SharedSlice]

	fresh : Str -> Str
	fresh = |value| {
		raw = bytes(value)
		utf8(List.with_capacity(raw.len()).concat(raw)).release_excess_capacity()
	}

	shape : Str, Shape -> { value : Str, holder : Str, holder_bytes : List(U8) }
	shape = |str_val, kind| {
		raw = bytes(str_val)
		match kind {
			Fresh => { value: fresh(str_val), holder: "", holder_bytes: [] }
			Spare => { value: Str.with_capacity(raw.len() + 32).concat(fresh(str_val)), holder: "", holder_bytes: [] }
			Slice => { value: window(fresh(str_val)).slice, holder: "", holder_bytes: [] }
			Shared => {
				v = fresh(str_val)
				{ value: v, holder: v, holder_bytes: raw }
			}
			SharedSlice => {
				{ owner, slice } = window(fresh(str_val))
				{ value: slice, holder: owner, holder_bytes: bytes(owner) }
			}
		}
	}

	matches : List(U8), List(U8), U64 -> Bool
	matches = |haystack, needle, at| {
		if at + needle.len() > haystack.len() {
			return False
		}
		var $i = at
		for byte in needle {
			if haystack.get($i) != Ok(byte) {
				return False
			}
			$i = $i + 1
		}
		True
	}

	content : List(U8), List(U8) -> [Valid, Length, Bytes]
	content = |expected, result| {
		if result.len() != expected.len() {
			Length
		} else if result != expected {
			Bytes
		} else {
			Valid
		}
	}

	check : List(U8), Str -> {}
	check = |expected, result| {
		if content(expected, result.to_utf8()) != Valid {
			crash "expected ${Str.inspect(expected)}, got ${Str.inspect(result.to_utf8())}"
		}
	}

	goals : List(Str)
	goals = ["empty", "inline limit", "heap boundary", "interior slice", "mutant:quadratic storage"]

	boundary! : U64 => {}
	boundary! = |length| {
		match length {
			0 => Star.mark!("empty")
			23 => Star.mark!("inline limit")
			24 => Star.mark!("heap boundary")
			_ => {}
		}
	}

	Budget : { calls : U64, bytes : U64 }

	none : Budget
	none = { calls: 0, bytes: 0 }

	over : Budget, Star.Stats -> [Valid, ExcessBytes, ExcessCalls]
	over = |limit, stats| {
		if stats.requested_bytes > limit.bytes {
			ExcessBytes
		} else if stats.allocs + stats.reallocs > limit.calls {
			ExcessCalls
		} else {
			Valid
		}
	}

	check_budget : Budget, Star.Stats -> {}
	check_budget = |limit, stats| {
		if OraclePolicy.lss_violated(over(limit, stats) != Valid) {
			crash "string budget ${Str.inspect(limit)} exceeded with ${Str.inspect(stats)}"
		}
	}

	# Copying an ever-growing prefix at each step requests triangular space.
	prefixes : U64, U64 -> List(List(U64))
	prefixes = |length, seed| {
		var $copies = List.with_capacity(length)
		for i in (0.U64).until(length) {
			$copies = $copies.append(List.repeat(seed, i + 1))
		}
		$copies
	}

	control! : Budget, U64, Star.Stats => {}
	control! = |limit, length, stats| {
		check_budget(limit, stats)
		if length == 24 {
			waste = Star.measure!("prefix copy control", || prefixes(length, stats.entry_live_bytes))
			if waste.value.len() != length or over(limit, waste.stats) != ExcessBytes {
				crash "quadratic storage went undetected"
			}
			Star.mark!("mutant:quadratic storage")
			if limit.calls == 1 {
				# Two tiny requests fit the byte limit for a 24-byte result.
				calls = Star.measure!(
					"extra request control",
					|| {
						(List.repeat(stats.entry_live_bytes.to_u8_wrap(), 1), List.repeat(stats.entry_live_bytes.to_u8_wrap(), 2))
					},
				)
				if calls.value.0.len() != 1 or calls.value.1.len() != 2 or over(limit, calls.stats) != ExcessCalls {
					crash "extra allocation went undetected"
				}
				Star.mark!("mutant:extra request")
			}
		}
	}
}
