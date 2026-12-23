app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Lanes
import OraclePolicy

## `load`, `store` and `append_to` of all eight SIMD vector types, and
## `U8x16.iter_list`. (`U16x8.load_units` and `U32x4.load_units` read lists
## of code units and are checked by `simdLoadUnits`.)
##
## The reference is a byte list: a load is the 16 bytes at the index read
## little-endian lane by lane, a store replaces exactly those 16 bytes, and an
## append adds them at the end. The index is in range exactly when
## `index + 16 <= len`, computed without overflow, so indices at the last
## valid offset, one past it, at the end, and near `U64.highest` (where a
## wrapping `index + 16` would pass a naive bound) all appear.
##
## Loads borrow their list and must not touch the heap. `store` and
## `append_to` update their list in place when it is unique: a unique list
## must not allocate for a store, nor for an append with 16 spare bytes. A
## shared list keeps its contents, checked against an independent snapshot,
## and costs at most one copy. Seamless slices are destinations as well as
## sources, both sole owners of their buffer and sharing it with a live
## parent, whose bytes outside the slice must stay unchanged.
Mem : {
	name : Str,
	kind : Lanes.Kind,
	load : List(U8), U64 -> Try(U128, [OutOfBounds]),
	store : U128, List(U8), U64 -> Try(List(U8), [OutOfBounds]),
	append : U128, List(U8) -> List(U8),
}

mems : List(Mem)
mems = [
	{ name: "U8x16", kind: Lanes.u8, load: |b, i| U8x16.load(b, i).map_ok(U8x16.to_u128_bits), store: |x, b, i| U8x16.from_u128_bits(x).store(b, i), append: |x, b| U8x16.from_u128_bits(x).append_to(b) },
	{ name: "I8x16", kind: Lanes.i8, load: |b, i| I8x16.load(b, i).map_ok(I8x16.to_u128_bits), store: |x, b, i| I8x16.from_u128_bits(x).store(b, i), append: |x, b| I8x16.from_u128_bits(x).append_to(b) },
	{ name: "U16x8", kind: Lanes.u16, load: |b, i| U16x8.load(b, i).map_ok(U16x8.to_u128_bits), store: |x, b, i| U16x8.from_u128_bits(x).store(b, i), append: |x, b| U16x8.from_u128_bits(x).append_to(b) },
	{ name: "I16x8", kind: Lanes.i16, load: |b, i| I16x8.load(b, i).map_ok(I16x8.to_u128_bits), store: |x, b, i| I16x8.from_u128_bits(x).store(b, i), append: |x, b| I16x8.from_u128_bits(x).append_to(b) },
	{ name: "U32x4", kind: Lanes.u32, load: |b, i| U32x4.load(b, i).map_ok(U32x4.to_u128_bits), store: |x, b, i| U32x4.from_u128_bits(x).store(b, i), append: |x, b| U32x4.from_u128_bits(x).append_to(b) },
	{ name: "I32x4", kind: Lanes.i32, load: |b, i| I32x4.load(b, i).map_ok(I32x4.to_u128_bits), store: |x, b, i| I32x4.from_u128_bits(x).store(b, i), append: |x, b| I32x4.from_u128_bits(x).append_to(b) },
	{ name: "U64x2", kind: Lanes.u64, load: |b, i| U64x2.load(b, i).map_ok(U64x2.to_u128_bits), store: |x, b, i| U64x2.from_u128_bits(x).store(b, i), append: |x, b| U64x2.from_u128_bits(x).append_to(b) },
	{ name: "I64x2", kind: Lanes.i64, load: |b, i| I64x2.load(b, i).map_ok(I64x2.to_u128_bits), store: |x, b, i| I64x2.from_u128_bits(x).store(b, i), append: |x, b| I64x2.from_u128_bits(x).append_to(b) },
]

Case : { bytes : List(U8), before : U8, after : U8, lanes : List(Lanes.Piece), index : Lanes.Piece, spare : U8 }

generator : Fuzz.Generator(Case)
generator = {
	bytes: Fuzz.list(Fuzz.u8, 64),
	before: Fuzz.u8_in(0, 15),
	after: Fuzz.u8_in(0, 15),
	lanes: Fuzz.list({ kind: Fuzz.u8_in(0, Lanes.piece_kinds - 1), raw: Fuzz.u64 }.Fuzz, 16),
	index: { kind: Fuzz.u8, raw: Fuzz.u64 }.Fuzz,
	spare: Fuzz.u8_in(0, 40),
}.Fuzz

## Offsets at both sides of the last valid one, at the end, near the
## largest index, misaligned, and random.
index_of : Lanes.Piece, U64 -> U64
index_of = |p, len| match p.kind % 9 {
	0 => 0
	1 => len.minus_saturated(16)
	2 => len.minus_saturated(15)
	3 => len
	4 => U64.highest
	5 => U64.highest - 15
	6 => U64.highest - 14
	7 => 1
	_ => p.raw % (len + 1)
}

## Exactly `index + 16 <= len`, without overflow.
fits : U64, U64 -> Bool
fits = |index, len| index <= len and len - index >= 16

## The reference store: 16 bytes replaced, every other byte kept.
stored : List(U8), U64, List(U8) -> Try(List(U8), [OutOfBounds])
stored = |bytes, index, vector| {
	if !fits(index, bytes.len()) {
		return Err(OutOfBounds)
	}
	var $out = List.with_capacity(bytes.len())
	var $i = 0.U64
	for byte in bytes {
		$out = $out.append(if ($i >= index and $i < index + 16) vector.get($i - index) ?? 0 else byte)
		$i = $i + 1
	}
	Ok($out)
}

## The reference load, as the 128 bits of the vector.
loaded : List(U8), U64 -> Try(U128, [OutOfBounds])
loaded = |bytes, index| {
	if !fits(index, bytes.len()) {
		return Err(OutOfBounds)
	}
	Ok(Lanes.pack(Lanes.u8, bytes.sublist({ start: index, len: 16 }).map(|b| b.to_i128())))
}

copy : List(U8) -> List(U8)
copy = |bytes| bytes.fold(List.with_capacity(bytes.len()), |out, byte| out.append(byte))

pad : U8 -> List(U8)
pad = |n| List.repeat(0xA5, n.to_u64())

## A seamless slice that is the only reference to its buffer.
sole_slice : List(U8), U8, U8 -> List(U8)
sole_slice = |bytes, before, after| pad(before).concat(copy(bytes)).concat(pad(after)).sublist({ start: before.to_u64(), len: bytes.len() })

Shape : [Unique, Spare, Shared, SoleSlice, SharedSlice]

## The live allocation count must return to `live` once a check's values
## are gone.
settled! : Str, U64 => {}
settled! = |label, live| {
	if Star.live_alloc_count!() != live {
		crash "${label}: live allocations ${Star.live_alloc_count!().to_str()} != ${live.to_str()}"
	}
}

## The live count right after a measured statement must equal the count
## before it: the operation consumed one list and returned one.
unchanged! : Str, U64, U64 => {}
unchanged! = |label, before, after| {
	if after != before {
		crash "${label}: live allocations went from ${before.to_str()} to ${after.to_str()}"
	}
}

## At most `allocs` allocator calls and the bytes of `bytes` copies of a
## list of `len` bytes, plus a fixed allowance for headers and rounding.
within! : Str, Star.Stats, U64, U64 => {}
within! = |label, stats, allocs, len| {
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > allocs or stats.requested_bytes > allocs * (2 * len + 64)) {
		crash "${label} used ${Str.inspect(stats)}, more than ${allocs.to_str()} buffers for ${len.to_str()} bytes"
	}
}

load! : Mem, Case, Shape, U64 => {}
load! = |mem, case, shape, index| {
	snapshot = copy(case.bytes)
	parent = pad(case.before).concat(snapshot).concat(pad(case.after))
	source = match shape {
		Unique => copy(case.bytes)
		Shared => case.bytes
		SharedSlice => parent.sublist({ start: case.before.to_u64(), len: snapshot.len() })
		Spare => copy(case.bytes).reserve(case.spare.to_u64())
		SoleSlice => sole_slice(case.bytes, case.before, case.after)
	}
	live = Star.live_alloc_count!()
	measured = Star.measure!("load", || (mem.load)(source, index))
	after = Star.live_alloc_count!()
	within!("${mem.name}.load", measured.stats, 0, 0)
	unchanged!("${mem.name}.load", live, after)
	expected = loaded(snapshot, index)
	if measured.value != expected {
		crash "${mem.name}.load(${index.to_str()}) of ${Str.inspect(snapshot)}: ${Str.inspect(measured.value)}"
	}
	match expected {
		Ok(bits) => {
			if index + 16 == snapshot.len() {
				Star.mark!("load at last offset")
			}
			# A load one byte further along.
			if loaded(snapshot.append(0), index + 1) != Ok(bits) {
				if (mem.load)(source, index) == loaded(snapshot.append(0), index + 1) {
					crash "a shifted load went undetected"
				}
				Star.mark!("mutant:load/offset-plus-1")
			}
		}
		Err(OutOfBounds) => {
			if index <= snapshot.len() and snapshot.len() >= 15 and index == snapshot.len() - 15 {
				Star.mark!("load one past last offset")
			}
		}
	}
	if source != snapshot or parent.sublist({ start: case.before.to_u64(), len: snapshot.len() }) != snapshot {
		crash "${mem.name}.load changed its list"
	}
}

store! : Mem, Case, Shape, U64, U128 => {}
store! = |mem, case, shape, index, bits| {
	snapshot = copy(case.bytes)
	vector = Lanes.unpack(Lanes.u8, bits).map(|b| b.to_u8_wrap())
	parent = pad(case.before).concat(snapshot).concat(pad(case.after))
	parent_snapshot = copy(parent)
	list = match shape {
		Unique => copy(case.bytes)
		Spare => copy(case.bytes).reserve(case.spare.to_u64())
		Shared => case.bytes
		SoleSlice => sole_slice(case.bytes, case.before, case.after)
		SharedSlice => parent.sublist({ start: case.before.to_u64(), len: snapshot.len() })
	}
	live = Star.live_alloc_count!()
	measured = Star.measure!("store", || (mem.store)(bits, list, index))
	after = Star.live_alloc_count!()
	expected = stored(snapshot, index, vector)
	if measured.value != expected {
		crash "${mem.name}.store at ${index.to_str()} of ${snapshot.len().to_str()} bytes from ${Str.inspect(shape)} storage: ${Str.inspect(measured.value)}"
	}
	shared = shape == Shared or shape == SharedSlice
	label = "${mem.name}.store on ${Str.inspect(shape)}"
	match expected {
		Ok(result) => {
			if shared {
				within!(label, measured.stats, 1, snapshot.len())
				if after > live + 1 {
					crash "${label} left more than its copy alive"
				}
				if result != snapshot {
					# Writing through to the alias would make case.bytes equal result.
					if case.bytes == result {
						crash "an aliased write went undetected"
					}
					Star.mark!("mutant:store/aliased-write")
				}
			} else {
				within!(label, measured.stats, 0, 0)
				unchanged!(label, live, after)
			}
			if index + 16 == snapshot.len() {
				Star.mark!("store at last offset")
			}
			if shape == SoleSlice and case.before > 0 {
				Star.mark!("store into a slice")
			}
			if index >= 1 {
				wrong = stored(snapshot, index - 1, vector)
				if wrong != expected {
					if wrong == measured.value {
						crash "a store one byte early went undetected"
					}
					Star.mark!("mutant:store/offset-minus-1")
				}
			}
			if measured.value == Err(OutOfBounds) {
				crash "store returned OutOfBounds on an in-bounds offset"
			}
			if index + 16 == snapshot.len() {
				# Refusing the last valid offset.
				if measured.value == Err(OutOfBounds) or Ok(result) == Err(OutOfBounds) {
					crash "a store refusing the last offset went undetected"
				}
				Star.mark!("mutant:store/rejects-last")
			}
		}
		Err(OutOfBounds) => {
			within!(label, measured.stats, 0, 0)
			if after > live {
				crash "${label} failed and left an allocation alive"
			}
			if index < U64.highest - 15 and index + 15 == snapshot.len() and snapshot.len() >= 15 {
				# A bound one too loose writes one byte past the end.
				if measured.value == Ok(snapshot) {
					crash "a store accepting one past the end went undetected"
				}
				Star.mark!("mutant:store/accepts-past-end")
			}
			if index > U64.highest - 16 and index.plus_wrap(16) <= snapshot.len() {
				# `index + 16 <= len` with a wrapping sum accepts this index.
				if measured.value == Ok(snapshot) or expected == Ok(snapshot) {
					crash "a wrapped store bound went undetected"
				}
				Star.mark!("mutant:store/wrapped-bound")
			}
		}
	}
	if shared and case.bytes != snapshot {
		crash "${label} changed the shared list"
	}
	if parent != parent_snapshot {
		crash "${label} changed the slice's parent"
	}
}

append! : Mem, Case, Shape, U128 => {}
append! = |mem, case, shape, bits| {
	snapshot = copy(case.bytes)
	vector = Lanes.unpack(Lanes.u8, bits).map(|b| b.to_u8_wrap())
	parent = pad(case.before).concat(snapshot).concat(pad(case.after))
	parent_snapshot = copy(parent)
	list = match shape {
		Unique => copy(case.bytes)
		Spare => copy(case.bytes).reserve(16 + case.spare.to_u64())
		Shared => case.bytes
		SoleSlice => sole_slice(case.bytes, case.before, case.after)
		SharedSlice => parent.sublist({ start: case.before.to_u64(), len: snapshot.len() })
	}
	live = Star.live_alloc_count!()
	measured = Star.measure!("append_to", || (mem.append)(bits, list))
	after = Star.live_alloc_count!()
	label = "${mem.name}.append_to on ${Str.inspect(shape)}"
	expected = snapshot.concat(vector)
	if measured.value != expected {
		crash "${label} of ${Str.inspect(snapshot)}: ${Str.inspect(measured.value)}"
	}
	match shape {
		Spare => {
			within!(label, measured.stats, 0, 0)
			unchanged!(label, live, after)
			Star.mark!("append in place")
		}
		Unique | SoleSlice => {
			within!(label, measured.stats, 1, expected.len())
			# An empty list owns no buffer, so its result is a new one.
			if after > live + (if (snapshot.is_empty()) 1 else 0) {
				crash "${label} left the old buffer alive"
			}
		}
		_ => {
			within!(label, measured.stats, 1, expected.len())
			if after > live + 1 {
				crash "${label} left more than its copy alive"
			}
		}
	}
	if !snapshot.is_empty() and vector.concat(snapshot) != expected {
		if vector.concat(snapshot) == measured.value {
			crash "a prepend went undetected"
		}
		Star.mark!("mutant:append/prepended")
	}
	if mem.kind.bits > 8 {
		big = List.join(vector.chunks_of(mem.kind.bits // 8).map(|lane| lane.rev()))
		if big != vector {
			if snapshot.concat(big) == measured.value {
				crash "big-endian lanes went undetected"
			}
			Star.mark!("mutant:append/big-endian")
		}
	}
	if case.bytes != snapshot or parent != parent_snapshot {
		crash "${label} changed a shared list"
	}
}

## The reference chunks: every full 16 bytes, then the rest.
chunked : List(U8) -> { chunks : List(U128), tail : List(U8) }
chunked = |bytes| {
	full = bytes.len() // 16
	chunks = List.repeat(0.U8, full).map_with_index(|_, i| Lanes.pack(Lanes.u8, bytes.sublist({ start: 16 * i, len: 16 }).map(|b| b.to_i128())))
	{ chunks, tail: bytes.drop_first(16 * full) }
}

iter! : Case, Shape => {}
iter! = |case, shape| {
	snapshot = copy(case.bytes)
	parent = pad(case.before).concat(snapshot).concat(pad(case.after))
	source = match shape {
		Unique => copy(case.bytes)
		Shared => case.bytes
		SharedSlice => parent.sublist({ start: case.before.to_u64(), len: snapshot.len() })
		_ => sole_slice(case.bytes, case.before, case.after)
	}
	live = Star.live_alloc_count!()
	split = Star.measure!("iter_list", || U8x16.iter_list(source))
	if Star.live_alloc_count!() > live + split.stats.allocs {
		crash "U8x16.iter_list left more alive than it allocated"
	}
	# The iterator may box its stepping closure; the tail is a slice.
	within!("U8x16.iter_list", split.stats, 1, 64)
	var $chunks = []
	for chunk in split.value.chunks {
		$chunks = $chunks.append(chunk.to_u128_bits())
	}
	expected = chunked(snapshot)
	if $chunks != expected.chunks or split.value.tail != expected.tail {
		crash "U8x16.iter_list of ${Str.inspect(snapshot)}: ${Str.inspect($chunks)} and ${Str.inspect(split.value.tail)}"
	}
	if !expected.chunks.is_empty() {
		if $chunks.drop_last(1) == expected.chunks {
			crash "a dropped chunk went undetected"
		}
		Star.mark!("mutant:iter_list/dropped-chunk")
	}
	if !expected.tail.is_empty() {
		if split.value.tail.drop_first(1) == expected.tail {
			crash "a short tail went undetected"
		}
		Star.mark!("mutant:iter_list/short-tail")
	}
	if snapshot.len() % 16 == 0 and !snapshot.is_empty() {
		Star.mark!("iter_list without tail")
	}
	if source != snapshot or parent.sublist({ start: case.before.to_u64(), len: snapshot.len() }) != snapshot {
		crash "U8x16.iter_list changed its list"
	}
}

## A copying store would fail the zero-allocation ceiling of a unique list.
copying_control! : Mem, Case, U64, U128 => {}
copying_control! = |mem, case, index, bits| {
	if fits(index, case.bytes.len()) {
		list = copy(case.bytes)
		alias = list
		measured = Star.measure!("copying store control", || (mem.store)(bits, list, index))
		if measured.stats.allocs + measured.stats.reallocs == 0 {
			crash "${mem.name}.store on a shared list did not copy"
		}
		if alias != case.bytes {
			crash "${mem.name}.store wrote through an alias"
		}
		Star.mark!("mutant:store/copied-unique")
	}
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.bytes.len() > 64 or case.lanes.len() > 16 or case.before > 15 or case.after > 15 or case.spare > 40 {
		return Fuzz.reject
	}
	index = index_of(case.index, case.bytes.len())
	# Each check must leave the live count where it found it.
	for mem in mems {
		bits = Lanes.pack(mem.kind, Lanes.from_pieces(mem.kind, case.lanes, []))
		for shape in [Unique, Spare, Shared, SoleSlice, SharedSlice] {
			before_load = Star.live_alloc_count!()
			load!(mem, case, shape, index)
			settled!("load check", before_load)
			before_store = Star.live_alloc_count!()
			store!(mem, case, shape, index, bits)
			settled!("store check", before_store)
			before_append = Star.live_alloc_count!()
			append!(mem, case, shape, bits)
			settled!("append check", before_append)
		}
		before_control = Star.live_alloc_count!()
		copying_control!(mem, case, index, bits)
		settled!("control", before_control)
	}
	for shape in [Unique, Shared, SoleSlice, SharedSlice] {
		before_iter = Star.live_alloc_count!()
		iter!(case, shape)
		settled!("iter_list check", before_iter)
	}
	if case.bytes.is_empty() {
		Star.mark!("empty list")
	}
	if index > U64.highest - 16 {
		Star.mark!("index near the largest")
	}
	Fuzz.keep
}

sample : U64, U8, U64 -> Case
sample = |len, index_kind, raw| {
	bytes: List.repeat(0.U8, len).map_with_index(|_, i| (i * 37 + 11).to_u8_wrap()),
	before: (len % 7).to_u8_wrap() + 1,
	after: 3,
	lanes: List.repeat(0.U8, 16).map_with_index(|_, j| { kind: (j % 13).to_u8_wrap(), raw: raw + j }),
	index: { kind: index_kind, raw },
	spare: (len % 5).to_u8_wrap(),
}

## Lengths around zero, one vector and the largest input, at every index
## kind.
examples : List(Fuzz.Example(Case))
examples = List.join([0.U64, 1, 15, 16, 17, 31, 32, 33, 47, 64].map(|len|
	[0.U8, 1, 2, 3, 4, 5, 6, 7].map(|kind|
		Fuzz.example({ name: "${len.to_str()} bytes, index kind ${kind.to_str()}", revision: "1", make: || sample(len, kind, len * 8 + kind.to_u64()) }))))

property = Fuzz.target_with!({
	name: "simdStore",
	examples,
	generator,
	test!,
	show: Str.inspect,
}).with_goals([
	"empty list",
	"index near the largest",
	"load at last offset",
	"load one past last offset",
	"store at last offset",
	"store into a slice",
	"append in place",
	"iter_list without tail",
	"mutant:load/offset-plus-1",
	"mutant:store/aliased-write",
	"mutant:store/offset-minus-1",
	"mutant:store/rejects-last",
	"mutant:store/accepts-past-end",
	"mutant:store/wrapped-bound",
	"mutant:store/copied-unique",
	"mutant:append/prepended",
	"mutant:append/big-endian",
	"mutant:iter_list/dropped-chunk",
	"mutant:iter_list/short-tail",
])

## Append `n` vectors to an empty list: amortized linear.
appends : U64 -> List(U8)
appends = |n| {
	var $out = []
	var $i = 0.U64
	while $i < n {
		$out = U32x4.splat($i.to_u32_wrap()).append_to($out)
		$i = $i + 1
	}
	$out
}

## Store a vector at every 16-byte offset of a unique list: linear.
stores : List(U8) -> List(U8)
stores = |bytes| {
	var $out = bytes
	var $i = 0.U64
	while $i + 16 <= $out.len() {
		$out = U8x16.splat($i.to_u8_wrap()).store($out, $i) ?? crash "in bounds"
		$i = $i + 16
	}
	$out
}

## Sum every chunk of a list: linear.
scan : List(U8) -> U64
scan = |bytes| {
	var $sum = 0.U64
	for chunk in U8x16.iter_list(bytes).chunks {
		$sum = $sum + chunk.sum_lanes().to_u64()
	}
	$sum
}

target = Star.suite([
	property,
	Bench.workload({ name: "append_to growth", cases: [1024, 4096, 16384, 65536], setup: |n| n, run: appends, max_growth: Linear }),
	Bench.in_place({ name: "store sweep", cases: [1024, 4096, 16384, 65536], setup: |n| List.repeat(0.U8, 16 * n), update: stores, max_growth: Linear }),
	Bench.workload({ name: "iter_list scan", cases: [1024, 4096, 16384, 65536], setup: |n| List.repeat(3.U8, 16 * n + 5), run: scan, max_growth: Linear }),
])
