app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Probe
import Wide

## Little-endian byte (de)serialization. `from_le_bytes(bytes, index)` for
## U16, I16, U32, I32, U64, I64, U128 and I128 reads the width's bytes at
## `index`, least significant first, or fails when they do not all fit; it
## never allocates or changes the list. `U64.append_le_bytes_to(value,
## bytes, count)` appends the `count` low bytes of `value`, least
## significant first, and fails when `count > 8`. It writes in place into a
## unique list with room (and returns a unique list untouched on `count == 0`),
## copies a shared list or slice at most once (including on `count == 0`, so
## its `result_unique` guarantee holds), and never changes an alias.
##
## `index_mode` 0 puts the window at the end of the list, `delta - 2`
## bytes away; 1 picks `index_raw % (len + 10)`; 2 is `U64.highest -
## index_raw % 16`, where `index + width` overflows.
Input : { bytes : List(U8), index_mode : U8, index_raw : U64, delta : U8, value : U64, count : U8, shape : U8, offset : U8 }

generator : Fuzz.Generator(Input)
generator = {
	bytes: Fuzz.list(Fuzz.u8, 40),
	index_mode: Fuzz.u8_in(0, 2),
	index_raw: Fuzz.u64,
	delta: Fuzz.u8_in(0, 4),
	value: Fuzz.u64,
	count: Fuzz.u8_in(0, 10),
	shape: Fuzz.u8_in(0, 4),
	offset: Fuzz.u8_in(1, 8),
}.Fuzz

widths : List(U64)
widths = [2, 4, 8, 16]

index_for : Input, U64, U64 -> U64
index_for = |input, len, width| match input.index_mode {
	0 => (len + input.delta.to_u64()).minus_saturated(width + 2)
	1 => input.index_raw % (len + 10)
	_ => U64.highest - input.index_raw % 16
}

## The bytes at `index` as a little-endian pattern, if the window fits.
window : List(U8), U64, U64 -> Try(U128, [OutOfBounds])
window = |bytes, index, width| {
	if index > bytes.len() or bytes.len() - index < width {
		return Err(OutOfBounds)
	}
	var $p = 0.U128
	for i in (0.U64).until(width) {
		b = bytes.get(index + i) ?? 0
		$p = $p.bitwise_or(b.to_u128().shl_wrap((8 * i).to_u8_wrap()))
	}
	Ok($p)
}

reversed : U128, U64 -> U128
reversed = |p, width| {
	var $out = 0.U128
	for i in (0.U64).until(width) {
		b = p.shr_zf_wrap((8 * i).to_u8_wrap()).bitwise_and(0xFF)
		$out = $out.bitwise_or(b.shl_wrap((8 * (width - 1 - i)).to_u8_wrap()))
	}
	$out
}

reads = |bytes, ix| {
	u16: U16.from_le_bytes(bytes, ix.w2),
	i16: I16.from_le_bytes(bytes, ix.w2),
	u32: U32.from_le_bytes(bytes, ix.w4),
	i32: I32.from_le_bytes(bytes, ix.w4),
	u64: U64.from_le_bytes(bytes, ix.w8),
	i64: I64.from_le_bytes(bytes, ix.w8),
	u128: U128.from_le_bytes(bytes, ix.w16),
	i128: I128.from_le_bytes(bytes, ix.w16),
}

Read : { name : Str, dest : Wide.Type, width : U64, index : U64, got : Try(Wide.Value, [OutOfBounds]) }

observe : _, _ -> List(Read)
observe = |r, ix| [
	{ name: "U16.from_le_bytes", dest: Wide.u16, width: 2, index: ix.w2, got: r.u16.map_ok(Wide.of_u16) },
	{ name: "I16.from_le_bytes", dest: Wide.i16, width: 2, index: ix.w2, got: r.i16.map_ok(Wide.of_i16) },
	{ name: "U32.from_le_bytes", dest: Wide.u32, width: 4, index: ix.w4, got: r.u32.map_ok(Wide.of_u32) },
	{ name: "I32.from_le_bytes", dest: Wide.i32, width: 4, index: ix.w4, got: r.i32.map_ok(Wide.of_i32) },
	{ name: "U64.from_le_bytes", dest: Wide.u64, width: 8, index: ix.w8, got: r.u64.map_ok(Wide.of_u64) },
	{ name: "I64.from_le_bytes", dest: Wide.i64, width: 8, index: ix.w8, got: r.i64.map_ok(Wide.of_i64) },
	{ name: "U128.from_le_bytes", dest: Wide.u128, width: 16, index: ix.w16, got: r.u128.map_ok(Wide.of_u128) },
	{ name: "I128.from_le_bytes", dest: Wide.i128, width: 16, index: ix.w16, got: r.i128.map_ok(Wide.of_i128) },
]

kill! : Str, Try(Wide.Value, [OutOfBounds]), Try(Wide.Value, [OutOfBounds]), Try(Wide.Value, [OutOfBounds]) => {}
kill! = |goal, want, got, mutated| {
	if mutated != want {
		if mutated == got {
			crash "${goal} went undetected"
		}
		Star.mark!(goal)
	}
}

## The same bytes in a storage shape: 0 exact capacity, 1 a full word of
## spare capacity, 2 room for `count` bytes only, 3 shared, 4 a seamless
## slice at a nonzero offset into a longer list.
Shaped : { list : List(U8), alias : List(U8), owner : List(U8) }

shaped : List(U8), U8, U8, U8 -> Shaped
shaped = |bytes, shape, offset, count| {
	copy = bytes.map(|b| b)
	match shape {
		0 => { list: copy, alias: [], owner: [] }
		1 => { list: filled(bytes, bytes.len() + 16), alias: [], owner: [] }
		2 => { list: filled(bytes, bytes.len() + count.to_u64()), alias: [], owner: [] }
		3 => { list: copy, alias: copy, owner: [] }
		_ => {
			front = List.repeat(0xAA, offset.to_u64())
			owner = front.concat(bytes).append(0x55)
			slice = owner.sublist({ start: offset.to_u64(), len: bytes.len() })
			{ list: slice, alias: [], owner }
		}
	}
}

## A unique list holding `bytes` with room for `capacity`.
filled : List(U8), U64 -> List(U8)
filled = |bytes, capacity| {
	var $out = List.with_capacity(capacity)
	for b in bytes {
		$out = $out.append(b)
	}
	$out
}

append_budget : U8, U64, U8 -> Probe.Budget
append_budget = |shape, len, count|
	if count > 8 {
		Probe.none
	} else if count == 0 {
		if shape == 3 or shape == 4 {
			# `listAppendLeBytes` makes shared inputs and slices unique even
			# when `count == 0` (`RocList.makeUniqueFor`).
			{ calls: 1, bytes: len + 64, live: 1 }
		} else {
			Probe.none
		}
	} else if shape == 1 or shape == 2 {
		Probe.none
	} else {
		# One new buffer, geometric growth at most doubling the result.
		{ calls: 1, bytes: 2 * (len + 8) + 64, live: 1 }
	}

le_bytes : U64, U8 -> List(U8)
le_bytes = |value, count| {
	var $out = []
	for i in (0.U8).until(count) {
		$out = $out.append(value.shr_zf_wrap(8 * i).bitwise_and(0xFF).to_u8_wrap())
	}
	$out
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.bytes.len() > 40 or input.index_mode > 2 or input.delta > 4 or input.count > 10 or input.shape > 4 or input.offset < 1 or input.offset > 8 {
		return Fuzz.reject
	}
	snapshot = input.bytes.map(|b| b)
	len = snapshot.len()
	ix = { w2: index_for(input, len, 2), w4: index_for(input, len, 4), w8: index_for(input, len, 8), w16: index_for(input, len, 16) }

	# Reading: every storage shape, nothing allocated, nothing changed.
	s = shaped(input.bytes, input.shape, input.offset, input.count)
	s_owner_snapshot = s.owner.map(|b| b)
	before = Star.live_alloc_count!()
	{ value: r, stats } = Star.measure!("from_le_bytes", || reads(s.list, ix))
	Probe.check!("from_le_bytes", Probe.none, stats)
	Probe.baseline!("from_le_bytes", before)
	if s.list != snapshot or s.alias != (if (input.shape == 3) snapshot else []) or s.owner != s_owner_snapshot {
		crash "from_le_bytes changed its list"
	}
	for o in observe(r, ix) {
		want = window(snapshot, o.index, o.width).map_ok(|p| Wide.from_pattern(p, o.dest))
		if o.got != want {
			crash "${o.name}(${Str.inspect(snapshot)}, ${o.index.to_str()}) returned ${Str.inspect(o.got)}, expected ${Str.inspect(want)}"
		}
		label = o.name
		match want {
			Ok(v) => {
				Star.mark!("${label} ok")
				if o.index + o.width == len {
					Star.mark!("${label} last window")
				}
				p = window(snapshot, o.index, o.width) ?? 0
				kill!("mutant:big endian", want, o.got, Ok(Wide.from_pattern(reversed(p, o.width), o.dest)))
				if o.dest.signed and v.neg {
					Star.mark!("${label} negative")
					kill!("mutant:zero extended", want, o.got, Ok(Wide.from_pattern(p, { name: "unsigned", width: o.dest.width, signed: Bool.False })))
				}
				if o.index + o.width == len {
					kill!("mutant:last window rejected", want, o.got, Err(OutOfBounds))
				}
			}
			Err(_) => {
				Star.mark!("${label} out of bounds")
				# A bound one byte too loose, or an `index + width` that wraps.
				kill!("mutant:accepts a short window", want, o.got, Ok(Wide.zero))
				if o.index > U64.highest - o.width {
					Star.mark!("${label} index overflow")
				}
			}
		}
	}

	# Appending.
	t = shaped(input.bytes, input.shape, input.offset, input.count)
	owner_snapshot = t.owner.map(|b| b)
	if (input.shape == 1 or input.shape == 2) and t.list.capacity() < len + input.count.to_u64() {
		crash "the in-place shape has capacity ${t.list.capacity().to_str()} for ${len.to_str()} + ${input.count.to_str()} bytes"
	}
	appended = Star.measure!("append_le_bytes_to", || input.value.append_le_bytes_to(t.list, input.count))
	Probe.check!("append_le_bytes_to", append_budget(input.shape, len, input.count), appended.stats)
	want = if (input.count > 8) Err(OutOfBounds) else Ok(snapshot.concat(le_bytes(input.value, input.count)))
	if appended.value != want {
		crash "U64.append_le_bytes_to(${input.value.to_str()}, ${Str.inspect(snapshot)}, ${input.count.to_str()}) returned ${Str.inspect(appended.value)}, expected ${Str.inspect(want)}"
	}
	if input.shape == 3 {
		if t.alias != snapshot {
			crash "append_le_bytes_to wrote through a shared alias"
		}
		Star.mark!("append shared")
		if t.alias.append(0) == snapshot {
			crash "a write through the alias went undetected"
		}
		Star.mark!("mutant:alias written")
	}
	if input.shape == 4 {
		if t.owner != owner_snapshot {
			crash "append_le_bytes_to wrote into the slice's backing list"
		}
		Star.mark!("append slice")
	}
	match want {
		Ok(bytes) => {
			Star.mark!(if (input.shape == 1 or input.shape == 2) "append in place" else "append copy")
			if input.count == 0 and (input.shape == 3 or input.shape == 4) and len > 0 {
				Star.mark!("append nothing shared")
			}
			if input.count == 8 {
				Star.mark!("append eight")
				kill_list!("mutant:eight rejected", want, appended.value, Err(OutOfBounds))
			}
			if input.count > 0 {
				low = le_bytes(input.value, input.count)
				kill_list!("mutant:big endian", want, appended.value, Ok(snapshot.concat(low.rev())))
				kill_list!("mutant:one byte short", want, appended.value, Ok(bytes.drop_last(1)))
			}
			if input.count < 8 {
				kill_list!("mutant:one byte long", want, appended.value, Ok(snapshot.concat(le_bytes(input.value, input.count + 1))))
			}
		}
		Err(_) => {
			Star.mark!("append count too large")
			kill_list!("mutant:nine accepted", want, appended.value, Ok(snapshot.concat(le_bytes(input.value, 8))))
		}
	}
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

kill_list! : Str, Try(List(U8), [OutOfBounds]), Try(List(U8), [OutOfBounds]), Try(List(U8), [OutOfBounds]) => {}
kill_list! = |goal, want, got, mutated| {
	if mutated != want {
		if mutated == got {
			crash "${goal} went undetected"
		}
		Star.mark!(goal)
	}
}

example : Str, List(U8), U8, U8, U8, U64, U8 -> Fuzz.Example(Input)
example = |name, bytes, index_mode, delta, shape, value, count|
	Fuzz.example({ name, revision: "1", make: || { bytes, index_mode, index_raw: 0, delta, value, count, shape, offset: 3 } })

sixteen : List(U8)
sixteen = [0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0A, 0x0B, 0x0C, 0x0D, 0x0E, 0x0F, 0x90]

property = Fuzz.target_with!({
	name: "convLeBytes",
	generator,
	examples: [
		example("empty", [], 0, 2, 0, 0x1234, 2),
		example("exact windows", sixteen, 0, 2, 0, 0x0102_0304_0506_0708, 8),
		example("one byte short", sixteen.drop_last(1), 0, 2, 1, 0xFF, 1),
		example("one past the end", sixteen, 0, 3, 2, 0x8000_0000_0000_0000, 8),
		example("negative windows", List.repeat(0xFF, 16), 0, 2, 3, U64.highest, 8),
		example("sliced", sixteen, 0, 1, 4, 0xABCD, 3),
		example("index overflow", sixteen, 2, 2, 0, 1, 9),
		example("count zero", sixteen, 1, 2, 3, 7, 0),
		example("count nine", sixteen, 1, 2, 1, 7, 9),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	["U16", "I16", "U32", "I32", "U64", "I64", "U128", "I128"].map(
		|t| {
			name = "${t}.from_le_bytes"
			base = ["${name} ok", "${name} last window", "${name} out of bounds", "${name} index overflow"]
			if (t.starts_with("I")) base.append("${name} negative") else base
		},
	).join().concat([
		"append in place",
		"append copy",
		"append shared",
		"append nothing shared",
		"append slice",
		"append eight",
		"append count too large",
		"mutant:big endian",
		"mutant:zero extended",
		"mutant:last window rejected",
		"mutant:accepts a short window",
		"mutant:alias written",
		"mutant:eight rejected",
		"mutant:one byte short",
		"mutant:one byte long",
		"mutant:nine accepted",
		"mutant:allocating conversion",
	]),
)

target = Star.suite([
	property,
	# Appending to a unique list with room must not copy it: constant cost
	# whatever its length.
	Bench.in_place({
		name: "append in place",
		cases: [1024, 4096, 16384, 65536],
		setup: |n| List.with_capacity(n + 64).concat(List.repeat(7, n)),
		update: |bytes| (0x0102_0304_0506_0708.U64).append_le_bytes_to(bytes, 8) ?? [],
		max_growth: Constant,
	}),
	# Reading the last word of a long list costs the same as the first.
	Bench.workload({
		name: "read at the end",
		cases: [1024, 4096, 16384, 65536],
		setup: |n| List.repeat(7, n),
		run: |bytes| U64.from_le_bytes(bytes, bytes.len() - 8),
		max_growth: Constant,
	}),
])
