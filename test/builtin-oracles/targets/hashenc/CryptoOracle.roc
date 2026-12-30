import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
import OraclePolicy

## One property shared by the SHA-256 and BLAKE3 digest APIs. Each algorithm
## passes its builtins and an independent reference digest written in plain
## Roc. A message is a random prefix followed by a repeated unit, so inputs
## reach multi-block (SHA-256) and multi-chunk tree (BLAKE3) sizes, and it is
## cut into chunks whose sizes cluster at the 55/56/63/64/65-byte padding
## edges and include empty chunks.
CryptoOracle :: {}.{
	Input : { prefix : List(U8), unit : List(U8), repeat : U16, cuts : List(U8), bad : U8, at : U8 }

	Algo(d, h) : {
		name : Str,
		kind : Str,
		hash : List(U8) -> d,
		hash_chunks : Iter(List(U8)) -> d,
		empty : () -> h,
		write : h, List(U8) -> h,
		finish : h -> d,
		to_bytes : d -> List(U8),
		to_hex : d -> Str,
		from_bytes : List(U8) -> Try(d, Crypto.DigestBytesErr),
		from_hex : Str -> Try(d, Crypto.DigestHexErr),
		is_eq : d, d -> Bool,
		to_inspect : d -> Str,
		reference : List(U8) -> List(U8),
		golden : List((Str, Input, Str)),
		max_message : U64,
	}

	Budget : { calls : U64, bytes : U64 }

	## A digest is one 32-byte list, so the result needs one allocation and
	## at most a small header beyond its bytes. It must never copy the input.
	digest_budget : Budget
	digest_budget = { calls: 1, bytes: 64 }

	## An incremental state is a constant-size buffer (SHA-256), or one with
	## a chaining-value stack bounded by the tree depth (BLAKE3).
	state_budget : Budget
	state_budget = { calls: 1, bytes: 2048 }

	nothing : Budget
	nothing = { calls: 0, bytes: 0 }

	over : Budget, Star.Stats -> [Within, ExcessCalls, ExcessBytes, Retained]
	over = |limit, stats| {
		if stats.allocs + stats.reallocs > limit.calls {
			ExcessCalls
		} else if stats.requested_bytes > limit.bytes {
			ExcessBytes
		} else if stats.exit_live_allocs > stats.entry_live_allocs + limit.calls {
			# Anything live beyond the result after the statement is a leak.
			Retained
		} else {
			Within
		}
	}

	within! : Str, Budget, Star.Stats => {}
	within! = |what, limit, stats| {
		checked_stats = {
			..stats,
			allocs: OraclePolicy.measured_allocations(stats.allocs),
			reallocs: OraclePolicy.measured_allocations(stats.reallocs),
			requested_bytes: OraclePolicy.measured_allocations(stats.requested_bytes),
		}
		verdict = over(limit, checked_stats)
		if verdict != Within {
			crash "${what}: ${Str.inspect(verdict)} against ${Str.inspect(limit)} with ${Str.inspect(stats)}"
		}
	}

	hex_digit : U8 -> U8
	hex_digit = |n| if (n < 10) '0' + n else 'a' + n - 10

	hex : List(U8) -> Str
	hex = |bytes| Str.from_utf8_lossy(bytes.fold([], |out, b| out.append(hex_digit(b // 16)).append(hex_digit(b % 16))))

	upper : Str -> Str
	upper = |text| Str.from_utf8_lossy(text.to_utf8().map(|c| if (c >= 'a' and c <= 'f') c - 32 else c))

	## Fresh storage, independent of any alias the builtin might write through.
	copy : List(U8) -> List(U8)
	copy = |bytes| bytes.fold(List.with_capacity(bytes.len()), |out, b| out.append(b))

	## A chunk size near a padding or block edge, or a raw small size.
	cut_size : U8 -> U64
	cut_size = |c| match c % 16 {
		0 => 0
		1 => 1
		2 => 55
		3 => 56
		4 => 63
		5 => 64
		6 => 65
		7 => 119
		8 => 128
		9 => 1023
		10 => 1024
		11 => 1025
		_ => (c // 16).to_u64()
	}

	message : Input -> List(U8)
	message = |input| {
		var $out = copy(input.prefix)
		for _ in (0.U16).until(input.repeat) {
			$out = $out.concat(input.unit)
		}
		$out
	}

	## Consecutive slices of `bytes`, in order. The final chunk keeps the
	## remainder, so their concatenation is always the whole message.
	chunks : List(U8), List(U8) -> List(List(U8))
	chunks = |bytes, cuts| {
		var $rest = bytes
		var $out = []
		for c in cuts {
			n = U64.min(cut_size(c), $rest.len())
			$out = $out.append($rest.take_first(n))
			$rest = $rest.drop_first(n)
		}
		$out.append($rest)
	}

	DigestVerdict : [Correct, WrongDigest]

	judge : List(U8), List(U8) -> DigestVerdict
	judge = |expected, actual| if (expected == actual) Correct else WrongDigest

	check_digest : Str, List(U8), List(U8) -> {}
	check_digest = |what, expected, actual| {
		if judge(expected, actual) != Correct {
			crash "${what}: expected ${hex(expected)}, got ${hex(actual)}"
		}
	}

	## The independent checks of one message against one algorithm.
	run! : Algo(d, h), Input => {}
	run! = |algo, input| {
		bytes = message(input)
		n = bytes.len()
		snapshot = copy(bytes)
		expected = (algo.reference)(snapshot)
		if expected.len() != 32 {
			crash "reference digest is not 32 bytes"
		}
		match n {
			0 => Star.mark!("empty message")
			55 => Star.mark!("55-byte message")
			56 => Star.mark!("56-byte message")
			63 => Star.mark!("63-byte message")
			64 => Star.mark!("64-byte message")
			65 => Star.mark!("65-byte message")
			_ => {}
		}
		if n > 1024 {
			Star.mark!("multi-chunk message")
		}

		# Named messages with published digests: the NIST SHA-256 examples or
		# the official BLAKE3 test vectors. The reference is pinned to them too.
		for (label, named, digest) in algo.golden {
			if named == input {
				if hex(expected) != digest {
					crash "reference disagrees with the published digest for ${label}"
				}
				if hex((algo.to_bytes)((algo.hash)(bytes))) != digest {
					crash "${algo.name} hash of ${label} is not the published digest"
				}
				Star.mark!("published: ${label}")
			}
		}

		# One-shot hashing on four storage shapes of the same message.
		unique = copy(snapshot)
		one = Star.measure!("hash unique", || (algo.hash)(unique))
		within!("hash unique", digest_budget, one.stats)
		check_digest("hash unique", expected, (algo.to_bytes)(one.value))

		shared = Star.measure!("hash shared", || (algo.hash)(bytes))
		within!("hash shared", digest_budget, shared.stats)
		check_digest("hash shared", expected, (algo.to_bytes)(shared.value))
		if bytes != snapshot {
			crash "hash changed a retained alias of its input"
		}

		owner = [0xA5, 0x5A, 0xC3].concat(snapshot).append(0x3C)
		slice = owner.sublist({ start: 3, len: n })
		viewed = Star.measure!("hash slice", || (algo.hash)(slice))
		within!("hash slice", digest_budget, viewed.stats)
		check_digest("hash slice", expected, (algo.to_bytes)(viewed.value))
		if slice != snapshot or owner.len() != n + 4 {
			crash "hash changed a slice or its owner"
		}

		spare = List.with_capacity(n + 77).concat(snapshot)
		roomy = Star.measure!("hash spare capacity", || (algo.hash)(spare))
		within!("hash spare capacity", digest_budget, roomy.stats)
		check_digest("hash spare capacity", expected, (algo.to_bytes)(roomy.value))

		# Chunked hashing, by hash_chunks and by threading a Hasher, for the
		# same cut. Every chunk is an interior slice of the message.
		parts = chunks(bytes, input.cuts)
		count = parts.len()
		if parts.any(|p| p.is_empty()) {
			Star.mark!("empty chunk")
		}
		if parts.any(|p| p.len() == 55 or p.len() == 56 or p.len() == 63 or p.len() == 64 or p.len() == 65) {
			Star.mark!("chunk at a padding edge")
		}
		folded = Star.measure!("hash chunks", || (algo.hash_chunks)(parts.iter()))
		within!("hash chunks", { calls: count + 2, bytes: state_budget.bytes * (count + 1) + digest_budget.bytes }, folded.stats)
		check_digest("hash_chunks", expected, (algo.to_bytes)(folded.value))

		start = Star.measure!("hasher empty", || (algo.empty)())
		within!("empty", state_budget, start.stats)
		var $hasher = start.value
		var $states = [start.value]
		for part in parts {
			before = $hasher
			step = Star.measure!("hasher write", || (algo.write)(before, part))
			within!("write", state_budget, step.stats)
			$hasher = step.value
			$states = $states.append(step.value)
		}
		hasher = $hasher
		done = Star.measure!("hasher finish", || (algo.finish)(hasher))
		within!("finish", digest_budget, done.stats)
		check_digest("threaded hasher", expected, (algo.to_bytes)(done.value))
		again = (algo.finish)(hasher)
		if !(algo.is_eq)(again, done.value) {
			crash "finishing a hasher twice changed its digest"
		}

		# Unique (unretained) Hasher.write chain can update state in place without leaks.
		Star.expect_no_leaks!(
			|| {
				var $unique_h = (algo.empty)()
				for part in parts {
					$unique_h = (algo.write)($unique_h, part)
				}
				unique_done = (algo.finish)($unique_h)
				check_digest("unique hasher", expected, (algo.to_bytes)(unique_done))
				unique_done
			},
		)

		# Every retained intermediate hasher still finishes its own prefix,
		# and can continue with a different suffix.
		var $prefix = []
		var $i = 0
		for state in $states {
			check_digest("retained hasher ${$i.to_str()}", (algo.reference)($prefix), (algo.to_bytes)((algo.finish)(state)))
			if $i < count {
				part = parts.get($i) ?? crash "chunk index"
				$prefix = $prefix.concat(part)
			}
			$i = $i + 1
		}
		if count >= 2 {
			Star.mark!("retained intermediate hasher")
			middle = $states.get(1) ?? crash "middle hasher"
			first = parts.get(0) ?? crash "first chunk"
			fork = (algo.finish)((algo.write)(middle, [0x80, 0x00, 0xFF]))
			check_digest("forked hasher", (algo.reference)(first.concat([0x80, 0x00, 0xFF])), (algo.to_bytes)(fork))
		}

		check_codec!(algo, input, expected, one.value)

		# Deterministic witnesses, each rejected on an input where the real
		# result passes.
		if count >= 2 {
			last = parts.last() ?? crash "last chunk"
			if !last.is_empty() {
				if judge(expected, (algo.reference)(bytes.drop_last(last.len()))) != WrongDigest {
					crash "dropping the final chunk went undetected"
				}
				Star.mark!("mutant:drop final chunk")
			}
			a = parts.get(0) ?? crash "chunk"
			b = parts.get(1) ?? crash "chunk"
			swapped = b.concat(a).concat(bytes.drop_first(a.len() + b.len()))
			if swapped != bytes {
				if judge(expected, (algo.reference)(swapped)) != WrongDigest {
					crash "reordering chunks went undetected"
				}
				Star.mark!("mutant:reorder chunks")
			}
		}
		if n == 55 or n == 56 or n == 63 or n == 64 {
			# A padding error that appends one more zero byte.
			if judge(expected, (algo.reference)(bytes.append(0))) != WrongDigest {
				crash "an extra padding byte went undetected"
			}
			Star.mark!("mutant:extra padding byte")
		}
		if n >= 64 {
			copied = Star.measure!("input copy control", || (algo.reference)(copy(bytes)).len())
			if copied.value != 32 or over(digest_budget, copied.stats) == Within {
				crash "copying the input went undetected"
			}
			Star.mark!("mutant:copied input")
		}
	}

	## Digest bytes and hex, both directions, with every error class.
	check_codec! : Algo(d, h), Input, List(U8), d => {}
	check_codec! = |algo, input, expected, digest| {
		text = hex(expected)
		bytes_out = Star.measure!("to_bytes", || (algo.to_bytes)(digest))
		within!("to_bytes", nothing, bytes_out.stats)
		check_digest("to_bytes", expected, bytes_out.value)
		hexed = Star.measure!("to_hex", || (algo.to_hex)(digest))
		within!("to_hex", { calls: 2, bytes: 160 }, hexed.stats)
		if hexed.value != text {
			crash "to_hex: expected ${text}, got ${hexed.value}"
		}
		inspected = (algo.to_inspect)(digest)
		if inspected != "${algo.kind}.Digest(\"${text}\")" {
			crash "to_inspect: got ${inspected}"
		}

		for spelling in [text, upper(text), Str.from_utf8_lossy(text.to_utf8().map_with_index(|c, i| if (i % 3 == 0 and c >= 'a') c - 32 else c))] {
			parsed = Star.measure!("from_hex", || (algo.from_hex)(spelling))
			within!("from_hex", { calls: 1, bytes: 64 }, parsed.stats)
			match parsed.value {
				Ok(back) => {
					check_digest("from_hex", expected, (algo.to_bytes)(back))
					if !(algo.is_eq)(back, digest) {
						crash "from_hex digest is not equal to the original"
					}
				}
				Err(_) => crash "from_hex rejected ${spelling}"
			}
			# Sliced Str into from_hex must preserve offsets and not mutate owner.
			hex_owner = "pad:${spelling}!"
			hex_slice = (hex_owner.drop_first_bytes(4) ?? crash "hex slice front").drop_last_bytes(1) ?? crash "hex slice back"
			match (algo.from_hex)(hex_slice) {
				Ok(back) => check_digest("sliced from_hex", expected, (algo.to_bytes)(back))
				Err(_) => crash "from_hex rejected sliced ${spelling}"
			}
			if hex_owner != "pad:${spelling}!" {
				crash "sliced from_hex mutated owner"
			}
		}

		owner = [1, 2].concat(expected).append(3)
		view = owner.sublist({ start: 2, len: 32 })
		wrapped = Star.measure!("from_bytes", || (algo.from_bytes)(view))
		within!("from_bytes", nothing, wrapped.stats)
		match wrapped.value {
			Ok(back) => {
				check_digest("from_bytes", expected, (algo.to_bytes)(back))
				if !(algo.is_eq)(back, digest) or !(algo.is_eq)(digest, back) {
					crash "from_bytes digest is not equal to the original"
				}
			}
			Err(_) => crash "from_bytes rejected 32 bytes"
		}

		# A digest one bit away, in either half, is a different digest.
		for flip in [(input.at % 16).to_u64(), 16 + (input.at % 16).to_u64()] {
			near = expected.update(flip, |b| b.bitwise_xor(1)) ?? crash "flip index"
			match (algo.from_bytes)(near) {
				Ok(other) =>
					if (algo.is_eq)(other, digest) {
						crash "is_eq ignored a flipped bit in byte ${flip.to_str()}"
					} else {
						{}
					}
				Err(_) => crash "from_bytes rejected 32 bytes"
			}
		}

		# Wrong byte lengths report the expected and actual lengths.
		short_len = (input.bad % 32).to_u64()
		for wrong in [expected.take_first(short_len), expected.concat(input.prefix.take_first(8)).append(0)] {
			result = Star.measure!("from_bytes wrong length", || (algo.from_bytes)(wrong))
			within!("from_bytes wrong length", nothing, result.stats)
			match result.value {
				Err(WrongLength({ expected: e, actual })) =>
					if e != 32 or actual != wrong.len() {
						crash "from_bytes reported ${e.to_str()} and ${actual.to_str()} for ${wrong.len().to_str()} bytes"
					}
				Ok(_) => crash "from_bytes accepted ${wrong.len().to_str()} bytes"
			}
		}
		Star.mark!("wrong byte length")

		# A hex string of the wrong length, counted in UTF-8 bytes.
		cut_hex = Str.from_utf8_lossy(text.to_utf8().take_first((input.at % 64).to_u64()))
		for wrong in [cut_hex, text.concat("0"), "é".concat(text.drop_prefix("ab"))] {
			match (algo.from_hex)(wrong) {
				Err(WrongLength({ expected: e, actual })) =>
					if e != 64 or actual != wrong.count_utf8_bytes() {
						crash "from_hex reported lengths ${e.to_str()} and ${actual.to_str()} for ${Str.inspect(wrong)}"
					}
				Err(InvalidHex(_)) if wrong.count_utf8_bytes() == 64 => {}
				_ => crash "from_hex accepted or misreported ${Str.inspect(wrong)}"
			}
		}
		Star.mark!("wrong hex length")

		# One invalid byte at a chosen index, after valid digits. A bad byte
		# later in the string must not hide the first one.
		position = (input.at % 64).to_u64()
		bad = if (is_hex(input.bad)) 'g' else input.bad
		if bad < 128 {
			marked = text.to_utf8().set(position, bad) ?? crash "hex index"
			doubled = if (position < 63) marked.set(63, 'x') ?? crash "hex index" else marked
			candidate = Str.from_utf8_lossy(doubled)
			parsed = Star.measure!("from_hex invalid", || (algo.from_hex)(candidate))
			within!("from_hex invalid", { calls: 1, bytes: 64 }, parsed.stats)
			match parsed.value {
				Err(InvalidHex({ index, byte })) =>
					if index != position or byte != bad {
						crash "from_hex reported InvalidHex at ${index.to_str()} byte ${byte.to_str()}, expected ${position.to_str()} byte ${bad.to_str()}"
					}
				_ => crash "from_hex accepted invalid hex ${Str.inspect(candidate)}"
			}
			Star.mark!("invalid hex digit")
			if hex_judge(position, bad, InvalidHex({ index: position + 1, byte: bad })) != WrongError {
				crash "an off-by-one error index went undetected"
			}
			Star.mark!("mutant:error index off by one")
		}
		# A multi-byte scalar is reported at its first byte.
		wide_at = (input.at % 63).to_u64()
		wide = Str.from_utf8_lossy(text.to_utf8().take_first(wide_at).concat([0xC3, 0xA9]).concat(text.to_utf8().drop_first(wide_at + 2)))
		match (algo.from_hex)(wide) {
			Err(InvalidHex({ index, byte })) =>
				if index != wide_at or byte != 0xC3 {
					crash "from_hex reported a multi-byte scalar at ${index.to_str()} byte ${byte.to_str()}"
				}
			_ => crash "from_hex accepted a non-ASCII digit"
		}
		Star.mark!("non-ASCII hex digit")

		if hexed.value.to_utf8().any(|c| c >= 'a') {
			if upper(hexed.value) == text {
				crash "uppercase hex went undetected"
			}
			Star.mark!("mutant:uppercase hex")
		}
	}

	is_hex : U8 -> Bool
	is_hex = |c| (c >= '0' and c <= '9') or (c >= 'a' and c <= 'f') or (c >= 'A' and c <= 'F')

	hex_judge : U64, U8, [InvalidHex({ index : U64, byte : U8 })] -> [Correct, WrongError]
	hex_judge = |position, bad, reported| match reported {
		InvalidHex({ index, byte }) => if (index == position and byte == bad) Correct else WrongError
	}

	generator : U64 -> Fuzz.Generator(Input)
	generator = |max_unit| {
		prefix: Fuzz.list(Fuzz.u8, 200),
		unit: Fuzz.list(Fuzz.u8, max_unit),
		repeat: Fuzz.u16_in(0, 40),
		cuts: Fuzz.list(Fuzz.u8, 8),
		bad: Fuzz.u8,
		at: Fuzz.u8,
	}.Fuzz

	sizes : List(U64)
	sizes = [1024, 4096, 16384, 65536, 262144]

	goals : Algo(d, h) -> List(Str)
	goals = |algo| [
		"hash unique",
		"hash shared",
		"hash slice",
		"hash spare capacity",
		"hash chunks",
		"hasher empty",
		"hasher write",
		"hasher finish",
		"empty message",
		"55-byte message",
		"56-byte message",
		"63-byte message",
		"64-byte message",
		"65-byte message",
		"multi-chunk message",
		"empty chunk",
		"chunk at a padding edge",
		"retained intermediate hasher",
		"wrong byte length",
		"wrong hex length",
		"invalid hex digit",
		"non-ASCII hex digit",
		"mutant:drop final chunk",
		"mutant:reorder chunks",
		"mutant:extra padding byte",
		"mutant:copied input",
		"mutant:error index off by one",
		"mutant:uppercase hex",
	].concat(algo.golden.map(|(label, _, _)| "published: ${label}"))

	suite : Algo(d, h), List((Str, Input)) -> Target
	suite = |algo, named| {
		examples = algo.golden.map(|(label, input, _)| (label, input)).concat(named).map(|(label, input)| Fuzz.example({ name: label, revision: "1", make: || input }))
		Fuzz.target_with!({
			name: algo.name,
			generator: generator(64),
			examples,
			test!: |input| {
				if input.cuts.len() > 8
					or input.prefix.len() > algo.max_message
					or (input.unit.is_empty() and input.repeat > 40)
					or (!input.unit.is_empty() and input.repeat.to_u64() > (algo.max_message - input.prefix.len()) // input.unit.len()) {
					return Fuzz.reject
				}
				run!(algo, input)
				Fuzz.keep
			},
			show: |input| Str.inspect({ ..input, prefix: input.prefix.take_first(64), unit: input.unit.take_first(64) }),
		}).with_goals(goals(algo))
	}
}
