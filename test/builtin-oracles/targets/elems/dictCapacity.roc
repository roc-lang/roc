app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import DictModel
import OraclePolicy

## `Dict.capacity` is "the number of entries the dictionary can hold before
## growing". A table made by `with_capacity`, `reserve` or
## `release_excess_capacity` is filled with new keys up to the capacity it
## reports, with keys and values built beforehand: the fill must not touch
## the allocator, and the live count must return to its baseline once the
## statement's values drop. The next insert past the reported capacity is
## allowed to grow. Runs over the three `DictModel` storage shapes.
Origin : [WithCapacity, Reserve(U8), Release(U8)]

Input : { requested : U8, origin : Origin }

## Build an empty or partially filled table with spare capacity from the
## chosen operation, and how many entries it already holds.
origin : DictModel.Shape(k, v), U64, Origin -> (Dict(k, v), U64)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
origin = |shape, n, from|
	match from {
		WithCapacity => (Dict.with_capacity(n), 0)
		Reserve(held) => {
			start = DictModel.build(shape, List.from_iter((0.U8).until(held % 8).iter()).map(|k| (k, k)), 0)
			(start.reserve(n), start.len())
		}
		Release(held) => {
			full = DictModel.build(shape, List.from_iter((0.U8).until(held % 8).iter()).map(|k| (k, k)), n)
			(full.release_excess_capacity(), full.len())
		}
	}

typed : Dict(k, v), U64 -> Dict(k, v)
typed = |_, n| Dict.with_capacity(n)

fill : Dict(k, v), List((k, v)) -> Dict(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
fill = |dict, pairs| {
	var $d = dict
	for i in (0.U64).until(pairs.len()) {
		(k, v) = pairs.get(i) ?? crash "missing pair"
		$d = $d.insert(k, v)
	}
	$d
}

Verdict : [Fits, Grew, Short]

judge : U64, U64, Star.Stats -> Verdict
judge = |capacity, len, stats|
	if len < capacity {
		Short
	} else if stats.allocs + stats.reallocs > 0 or stats.requested_bytes > 0 {
		Grew
	} else {
		Fits
	}

run! : DictModel.Shape(k, v), Input => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
run! = |shape, input| {
	before = Star.live_alloc_count!()
	fill_to_capacity!(shape, input)
	after = Star.live_alloc_count!()
	if after != before {
		crash "filling to capacity (${shape.name}) left ${after.to_str()} live allocations instead of ${before.to_str()}"
	}
	Star.mark!(shape.name)
}

fill_to_capacity! : DictModel.Shape(k, v), Input => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
fill_to_capacity! = |shape, input| {
	n = input.requested.to_u64() % 128
	(table, held) = origin(shape, n, input.origin)
	capacity = table.capacity()
	room = match input.origin {
		Release(_) => 0
		_ => n
	}
	if capacity < held + room {
		crash "Dict capacity (${shape.name}) is below the requested room"
	}
	# Released storage keeps no more room than a table sized for its entries.
	match input.origin {
		Release(_) =>
			if capacity > typed(table, held).capacity() {
				crash "Dict.release_excess_capacity (${shape.name}) kept ${capacity.to_str()} slots for ${held.to_str()} entries"
			}
		_ => {}
	}
	# New keys 32.. never collide with the held keys 0..7.
	pairs = List.from_iter((0.U64).until(capacity - held).iter()).map(|i| ((shape.key)((32 + i).to_u8_wrap()), (shape.value)(i.to_u8_wrap())))
	filled = Star.measure!("fill to capacity", || fill(table, pairs))
	checked_stats = {
		..filled.stats,
		allocs: OraclePolicy.measured_allocations(filled.stats.allocs),
		reallocs: OraclePolicy.measured_allocations(filled.stats.reallocs),
		requested_bytes: OraclePolicy.measured_allocations(filled.stats.requested_bytes),
	}
	match judge(capacity, filled.value.len(), checked_stats) {
		Fits => {}
		reason => crash "Dict (${shape.name}, ${Str.inspect(input.origin)}, n ${n.to_str()}) reported capacity ${capacity.to_str()} but filling it ${Str.inspect(reason)}: ${Str.inspect(filled.stats)}"
	}
	if filled.value.len() != capacity or pairs.any(|(k, _)| !filled.value.contains(k)) {
		crash "filling to capacity (${shape.name}) lost an entry"
	}
	if capacity > 0 {
		if judge(capacity, filled.value.len(), { ..filled.stats, reallocs: 1 }) != Grew {
			crash "a growing fill went undetected"
		}
		Star.mark!("mutant:grew within capacity")
		Star.mark!("nonempty capacity")
	}
	if judge(capacity + 1, filled.value.len(), filled.stats) != Short {
		crash "an overstated capacity went undetected"
	}
	Star.mark!("mutant:overstated capacity")
	# One more entry may grow, but must keep every entry.
	grown = filled.value.insert((shape.key)(31), (shape.value)(31))
	if grown.len() != capacity + 1 or grown.capacity() < capacity + 1 {
		crash "inserting past capacity (${shape.name}) lost an entry or room"
	}
	match input.origin {
		WithCapacity => Star.mark!("with_capacity")
		Reserve(_) => Star.mark!("reserve")
		Release(_) => Star.mark!("release")
	}
	if pairs.len() == 0 {
		Star.mark!("already full")
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	run!(DictModel.bytes, input)
	run!(DictModel.heap, input)
	run!(DictModel.nested, input)
	Fuzz.keep
}

generator : Fuzz.Generator(Input)
generator = Fuzz.map2(
	Fuzz.u8,
	Fuzz.map2(
		Fuzz.u8_in(0, 2),
		Fuzz.u8,
		|kind, held|
			match kind {
				0 => WithCapacity
				1 => Reserve(held)
				_ => Release(held)
			},
	),
	|requested, from| { requested, origin: from },
)

cases : List((Str, Input))
cases = [
	("zero", { requested: 0, origin: WithCapacity }),
	("one", { requested: 1, origin: WithCapacity }),
	("five", { requested: 5, origin: WithCapacity }),
	("bucket edge", { requested: 6, origin: WithCapacity }),
	("thirteen", { requested: 13, origin: WithCapacity }),
	("large", { requested: 127, origin: WithCapacity }),
	("reserve onto entries", { requested: 9, origin: Reserve(3) }),
	("reserve zero", { requested: 0, origin: Reserve(7) }),
	("release partial", { requested: 40, origin: Release(5) }),
	("release empty", { requested: 40, origin: Release(0) }),
]

property = Fuzz.target_with!({
	examples: cases.map(|(name, input)| Fuzz.example({ name, revision: "1", make: || input })),
	name: "elemsDictCapacity",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(["bytes", "heap", "nested", "fill to capacity", "with_capacity", "reserve", "release", "nonempty capacity", "already full", "mutant:grew within capacity", "mutant:overstated capacity"])

target = Star.suite([
	property,
	Bench.in_place({
		name: "fill reserved table",
		cases: [128, 256, 512, 1024, 2048, 4096, 8192],
		setup: |n| {
			table = Dict.with_capacity(n)
			{ table, keys: List.from_iter((0.U64).until(table.capacity()).iter()) }
		},
		update: |{ table, keys }| { table: keys.fold(table, |d, k| d.insert(k, k)), keys },
		max_growth: Linear,
	}),
])
