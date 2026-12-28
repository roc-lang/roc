import pf.Fuzz
import pf.Star
import OraclePolicy

StrKit :: {}.{
	# Shared pieces for the `str` family. Texts are byte lists composed from
	# typed UTF-8 pieces, so a property always holds an independent byte
	# model of every string it builds. Storage shapes turn the same bytes
	# into strings with different ownership, and budgets bound the
	# allocator traffic of exactly one measured operation.

	## One UTF-8 construct per code. The table puts ASCII letters next to
	## the bytes just outside the letter ranges ('@', '[', '`', '{'),
	## multibyte scalars whose lead or final bytes look like letters once
	## bit 7 or bit 5 is ignored (Ã, é/É, ß), Unicode-only case pairs (K
	## sign, long s, dotless i), NUL, escapes and runs that reach the heap.
	piece : U8 -> List(U8)
	piece = |code| match code % 32 {
		0 => ['a']
		1 => ['b']
		2 => ['Z']
		3 => ['z']
		4 => ['A']
		5 => ['@']
		6 => ['[']
		7 => ['`']
		8 => ['{']
		9 => [' ']
		10 => [',']
		11 => [0]
		12 => [0xC3, 0xA9]
		13 => [0xC3, 0x89]
		14 => [0xC3, 0x83]
		15 => [0xE4, 0xB8, 0x96]
		16 => [0xF0, 0x9F, 0xA6, 0x86]
		17 => [0xE2, 0x84, 0xAA]
		18 => ['a', 'b']
		19 => [0x7F]
		20 => ['5']
		21 => ['x', 'y', 'z']
		22 => List.repeat('x', 20)
		23 => ['a', 'B', 'c', 'D', 'e', 'F', 'g', 'H']
		24 => [0xC3, 0x9F]
		25 => ['\\']
		26 => ['"']
		27 => ['\n']
		28 => ['Q']
		29 => ['q']
		30 => [0xC5, 0xBF]
		_ => [0xC4, 0xB1]
	}

	## A small alphabet that makes repeated and overlapping matches likely.
	narrow : U8 -> List(U8)
	narrow = |code| match code % 8 {
		0 => ['a']
		1 => ['b']
		2 => ['a', 'b']
		3 => [0xC3, 0xA9]
		4 => [0xF0, 0x9F, 0xA6, 0x86]
		5 => [',']
		6 => [0]
		_ => ['a', 'a']
	}

	join_pieces : List(U8), (U8 -> List(U8)) -> List(U8)
	join_pieces = |codes, table| codes.fold([], |acc, code| acc.concat(table(code)))

	## Up to `max` pieces from `table`.
	text_with : (U8 -> List(U8)), U64 -> Fuzz.Generator(List(U8))
	text_with = |table, max| Fuzz.map(Fuzz.list(Fuzz.u8, max), |codes| join_pieces(codes, table))

	text : U64 -> Fuzz.Generator(List(U8))
	text = |max| text_with(piece, max)

	## Mutated encoded seeds can carry any bytes in a text field. Properties
	## reject those instead of decoding them.
	valid : List(U8) -> Bool
	valid = |bytes| Str.from_utf8(bytes).is_ok()

	utf8 : List(U8) -> Str
	utf8 = |bytes| Str.from_utf8(bytes) ?? crash "invalid UTF-8 fixture"

	## A string that owns a copy of `bytes`: inline below 24 bytes, exact
	## heap storage from 24. (`Str.from_utf8` alone returns a seamless slice
	## of its list, so the release is what makes the storage the string's own.)
	fresh : List(U8) -> Str
	fresh = |bytes| utf8(List.with_capacity(bytes.len()).concat(bytes)).release_excess_capacity()

	## An independent byte snapshot of a string, read one byte at a time.
	bytes_of : Str -> List(U8)
	bytes_of = |value| List.from_iter(value.iter_utf8())

	is_letter : U8 -> Bool
	is_letter = |byte| (byte >= 'A' and byte <= 'Z') or (byte >= 'a' and byte <= 'z')

	## Fold ASCII letters to lowercase and compare everything else exactly.
	caseless_bytes : List(U8), List(U8) -> Bool
	caseless_bytes = |left, right| {
		if left.len() != right.len() {
			return False
		}
		var $i = 0
		for byte in left {
			other = right.get($i) ?? crash "caseless index"
			if lower_byte(byte) != lower_byte(other) {
				return False
			}
			$i = $i + 1
		}
		True
	}

	lower_byte : U8 -> U8
	lower_byte = |byte| if (byte >= 'A' and byte <= 'Z') byte + 32 else byte

	upper_byte : U8 -> U8
	upper_byte = |byte| if (byte >= 'a' and byte <= 'z') byte - 32 else byte

	## Whether `needle` occurs in `haystack` at byte offset `at`.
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

	## Byte offsets of the first and last occurrences, scanning forwards and
	## backwards one offset at a time. The empty needle occurs at 0 and at
	## the end.
	first_index : List(U8), List(U8) -> Try(U64, [NotFound])
	first_index = |haystack, needle| {
		var $i = 0
		while $i + needle.len() <= haystack.len() {
			if matches(haystack, needle, $i) {
				return Ok($i)
			}
			$i = $i + 1
		}
		Err(NotFound)
	}

	last_index : List(U8), List(U8) -> Try(U64, [NotFound])
	last_index = |haystack, needle| {
		if needle.len() > haystack.len() {
			return Err(NotFound)
		}
		var $i = haystack.len() - needle.len() + 1
		while $i > 0 {
			$i = $i - 1
			if matches(haystack, needle, $i) {
				return Ok($i)
			}
		}
		Err(NotFound)
	}

	## Bytes of `bytes` with the case of each ASCII letter flipped where the
	## matching flip byte is odd.
	flipped : List(U8), List(U8) -> List(U8)
	flipped = |bytes, flips| {
		var $out = List.with_capacity(bytes.len())
		var $i = 0
		for byte in bytes {
			flip = if (flips.is_empty()) 1 else flips.get($i % flips.len()) ?? 0
			$out = $out.append(if (is_letter(byte) and flip % 2 == 1) byte.bitwise_xor(0x20) else byte)
			$i = $i + 1
		}
		$out
	}

	## Change one byte so that the pair differs only in a way a careless
	## caseless comparison would ignore: an ASCII non-letter traded for its
	## 0x20 partner ('@' and '`', '[' and '{', digits and controls), or bit 5 of
	## the final byte of a multibyte scalar (é and É). Validity is preserved.
	near_miss : List(U8), U64 -> List(U8)
	near_miss = |bytes, at| {
		n = bytes.len()
		var $i = 0
		while $i < n {
			index = (at + $i) % n
			byte = bytes.get(index) ?? 0
			next = bytes.get(index + 1) ?? 0
			ascii_partner = byte < 0x80 and !is_letter(byte) and !is_letter(byte.bitwise_xor(0x20)) and (byte.bitwise_xor(0x20)) < 0x80
			final_continuation = byte >= 0x80 and byte < 0xC0 and (next < 0x80 or next >= 0xC0)
			if ascii_partner or final_continuation {
				return bytes.set(index, byte.bitwise_xor(0x20)) ?? crash "near miss index"
			}
			$i = $i + 1
		}
		bytes
	}

	## Drop the final scalar so the pair has a common caseless prefix.
	truncated : List(U8) -> List(U8)
	truncated = |bytes| {
		var $end = bytes.len()
		while $end > 0 {
			$end = $end - 1
			byte = bytes.get($end) ?? 0
			if byte < 0x80 or byte >= 0xC0 {
				break
			}
		}
		bytes.take_first($end)
	}

	## A needle cut from `text` at scalar-aligned offsets chosen by `start`
	## and `len`, the same with one extra byte, or the unrelated `alt`.
	cut_needle : List(U8), List(U8), U8, U8, U8 -> List(U8)
	cut_needle = |bytes, alt, start_code, len_code, mode| {
		n = bytes.len()
		cut = |at| {
			var $i = at
			while $i < n and (bytes.get($i) ?? 0) >= 0x80 and (bytes.get($i) ?? 0) < 0xC0 {
				$i = $i + 1
			}
			$i
		}
		start = cut(if (n == 0) 0 else start_code.to_u64() % (n + 1))
		end = cut(if (n == 0) 0 else start + len_code.to_u64() % (n - start + 1))
		cut_out = bytes.sublist({ start, len: end - start })
		match mode % 4 {
			0 | 1 => cut_out
			2 => cut_out.append('b')
			_ => alt
		}
	}

	## Storage shapes. `Fresh` is inline below 24 bytes and exact heap
	## storage from 24. `Spare` is unique heap storage with 32 spare bytes,
	## even for short text. `Slice` is a unique seamless slice at a nonzero
	## offset whose parent is gone. `Shared` keeps an alias alive, and
	## `SharedSlice` keeps the slice's parent alive.
	Kind : [Fresh, Spare, Slice, Shared, SharedSlice]

	kind_of : U8 -> Kind
	kind_of = |code| match code % 5 {
		0 => Fresh
		1 => Spare
		2 => Slice
		3 => Shared
		_ => SharedSlice
	}

	kind_name : Kind -> Str
	kind_name = |kind| match kind {
		Fresh => "fresh"
		Spare => "spare"
		Slice => "slice"
		Shared => "shared"
		SharedSlice => "shared slice"
	}

	unique : Kind -> Bool
	unique = |kind| match kind {
		Fresh | Spare | Slice => True
		Shared | SharedSlice => False
	}

	## Whether the shape keeps its bytes in a heap allocation.
	on_heap : Kind, U64 -> Bool
	on_heap = |kind, n| match kind {
		Fresh | Shared => n >= 24
		Spare => True
		Slice | SharedSlice => n > 0
	}

	## The alias or parent that a shared shape keeps alive, and its bytes.
	## Callers destructure `{ value, held }` so that only `held` survives.
	Held : { holder : Str, holder_bytes : List(U8) }

	Shaped : { value : Str, held : Held }

	unheld : Held
	unheld = { holder: "", holder_bytes: [] }

	# 26 bytes, so the parent of a slice is always on the heap.
	pad : List(U8)
	pad = "<retained parent padding>".to_utf8()

	window : List(U8) -> { owner : Str, slice : Str }
	window = |bytes| {
		owner = fresh(pad.concat(bytes).append('>'))
		rest = owner.drop_first_bytes(pad.len()) ?? crash "bad leading cut"
		slice = rest.drop_last_bytes(1) ?? crash "bad trailing cut"
		{ owner, slice }
	}

	shape : List(U8), Kind -> Shaped
	shape = |bytes, kind| match kind {
		Fresh => { value: fresh(bytes), held: unheld }
		Spare => { value: Str.with_capacity(bytes.len() + 32).concat(fresh(bytes)), held: unheld }
		Slice => { value: window(bytes).slice, held: unheld }
		Shared => {
			value = fresh(bytes)
			{ value, held: { holder: value, holder_bytes: bytes } }
		}
		SharedSlice => {
			{ owner, slice } = window(bytes)
			{ value: slice, held: { holder: owner, holder_bytes: pad.concat(bytes).append('>') } }
		}
	}

	## The alias or parent a shared shape kept alive still has its bytes.
	holder_intact : Held -> Bool
	holder_intact = |held| bytes_of(held.holder) == held.holder_bytes

	Budget : { calls : U64, bytes : U64, live : U64 }

	none : Budget
	none = { calls: 0, bytes: 0, live: 0 }

	## One new string of `n` bytes: inline below 24 bytes, otherwise one
	## request for the bytes and an 8-byte reference count.
	copy : U64 -> Budget
	copy = |n| if (n < 24) none else { calls: 1, bytes: n + 8, live: 1 }

	plus : Budget, Budget -> Budget
	plus = |a, b| { calls: a.calls + b.calls, bytes: a.bytes + b.bytes, live: a.live + b.live }

	Verdict : [Within, ExcessCalls, ExcessBytes, Retained]

	## Requests, requested bytes and allocations still live at the end of
	## the measured statement, which holds only the result.
	over : Budget, Star.Stats -> Verdict
	over = |limit, stats| {
		if stats.allocs + stats.reallocs > limit.calls {
			ExcessCalls
		} else if stats.requested_bytes > limit.bytes {
			ExcessBytes
		} else if stats.exit_live_allocs > stats.entry_live_allocs + limit.live {
			Retained
		} else {
			Within
		}
	}

	check_budget : Str, Budget, Star.Stats -> {}
	check_budget = |label, limit, stats| {
		checked_stats = {
			..stats,
			allocs: OraclePolicy.measured_allocations(stats.allocs),
			reallocs: OraclePolicy.measured_allocations(stats.reallocs),
			requested_bytes: OraclePolicy.measured_allocations(stats.requested_bytes),
		}
		verdict = over(limit, checked_stats)
		if verdict != Within {
			crash "${label}: ${Str.inspect(verdict)} for budget ${Str.inspect(limit)}: ${Str.inspect(stats)}"
		}
	}

	## A defective implementation that copies its input once more, or keeps
	## a scratch allocation alive, must exceed the operation's budget.
	resource_controls! : Budget, U64 => {}
	resource_controls! = |limit, n| {
		extra = Star.measure!("extra request control", || fresh(List.repeat('e', n + limit.bytes + 24)))
		if over(limit, extra.stats) != ExcessCalls and over(limit, extra.stats) != ExcessBytes {
			crash "an extra copy went undetected"
		}
		if limit.calls == 0 {
			Star.mark!("mutant:extra copy")
		}
		if limit.calls >= 1 {
			# One more tiny request than the budget allows, within its bytes.
			tiny = Star.measure!("extra call control", || List.repeat(n.to_u8_wrap(), limit.calls + 1).map(|byte| [byte]))
			if tiny.value.len() != limit.calls + 1 or over(limit, tiny.stats) != ExcessCalls {
				crash "an extra allocation call went undetected"
			}
			Star.mark!("mutant:extra call")
		}
	}

	## Distinguish wrong contents from a corrupted alias or parent.
	Outcome : [Correct, WrongLength, WrongBytes, CorruptHolder]

	judge : List(U8), List(U8), Held, List(U8) -> Outcome
	judge = |expected, actual, held, holder_now| {
		if actual.len() != expected.len() {
			WrongLength
		} else if actual != expected {
			WrongBytes
		} else if holder_now != held.holder_bytes {
			CorruptHolder
		} else {
			Correct
		}
	}

	boundary! : U64 => {}
	boundary! = |n| {
		if n == 0 {
			Star.mark!("empty")
		} else if n < 24 {
			Star.mark!("inline")
		} else {
			Star.mark!("heap")
		}
		if n == 23 or n == 24 {
			Star.mark!("inline limit")
		}
	}

	boundary_goals : List(Str)
	boundary_goals = ["empty", "inline", "heap", "inline limit"]

	shape_goals : List(Str)
	shape_goals = ["fresh", "spare", "slice", "shared", "shared slice"]

	sizes : List(U64)
	sizes = [256, 512, 1024, 2048, 4096, 8192, 16384, 32768]

	sample : U64 -> Str
	sample = |n| "xY".repeat(n // 2)
}
