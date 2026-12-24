app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe
import OraclePolicy

## List.tally.
##
## The reference keeps a linear list of (byte, count) pairs in order of first
## appearance and builds fresh items. The result owns its entry buffer and one
## item per distinct value, so every repeated item is released during the call.
## Allocation requests depend on the distinct items only: at most those of
## inserting each of them once into an empty Dict.
Input : { keys : List(U8), rule : U8 }

## Narrow the bytes so that items repeat. Rule 0 leaves them as they are.
narrow : List(U8), U8 -> List(U8)
narrow = |keys, rule| {
	var $out = List.with_capacity(keys.len())
	var $i = 0
	while $i < keys.len() {
		k = keys.get($i) ?? crash "narrow index"
		$out = $out.append(if (rule % 8 == 0) k else k % (rule % 8))
		$i = $i + 1
	}
	$out
}

## Unlike ListHoProbe.text, distinct bytes give distinct strings.
text : U8, U64 -> Str
text = |k, i| if (k % 4 == 0) k.to_str() else ListHoProbe.text(k, i)

texts : U8, U64 -> List(Str)
texts = |k, i| [text(k, i), text(k // 2 + 1, i)]

model : List(U8) -> List((U8, U64))
model = |keys| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		k = keys.get($i) ?? crash "model index"
		var $next = List.with_capacity($out.len() + 1)
		var $found = False
		var $j = 0
		while $j < $out.len() {
			(key, n) = $out.get($j) ?? crash "model pair"
			if key == k {
				$found = True
				$next = $next.append((key, n + 1))
			} else {
				$next = $next.append((key, n))
			}
			$j = $j + 1
		}
		$out = if ($found) $next else $next.append((k, 1))
		$i = $i + 1
	}
	$out
}

pairs : List((U8, U64)), (U8, U64 -> a) -> List((a, U64))
pairs = |counts, make| {
	var $out = List.with_capacity(counts.len())
	var $i = 0
	while $i < counts.len() {
		(k, n) = counts.get($i) ?? crash "pairs index"
		$out = $out.append((make(k, $i), n))
		$i = $i + 1
	}
	$out
}

distinct_heap : List((U8, U64)), (U8, U64 -> a), (a -> U64) -> U64
distinct_heap = |counts, make, heap| {
	var $total = 0
	var $i = 0
	while $i < counts.len() {
		(k, _) = counts.get($i) ?? crash "distinct_heap index"
		$total = $total + heap(make(k, $i))
		$i = $i + 1
	}
	$total
}

## The requests made by inserting each distinct item once into an empty Dict.
insert_requests! : List((U8, U64)), (U8, U64 -> a) => U64 where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
insert_requests! = |counts, make| {
	items = pairs(counts, make)
	built = Star.measure!(
		"distinct inserts",
		|| items.fold(Dict.empty(), |dict, (item, n)| dict.insert(item, n)),
	)
	if built.value.len() != counts.len() {
		crash "distinct inserts lost an item"
	}
	built.stats.allocs + built.stats.reallocs
}

tally! : List(U8), ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64) => {} where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
tally! = |keys, shape, make, pad, heap| {
	counts = model(keys)
	limit = insert_requests!(counts, make)
	_ = ListHoProbe.run!({
		label: "tally",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.tally().to_list(),
		expected: pairs(counts, make),
		storage: ListHoProbe.own,
		owned: if (ListHoProbe.retains(shape)) 0 else distinct_heap(counts, make, heap),
		limit,
	})
	{}
}

## Items that are equal by `id` alone, so the kept representative shows.
Tagged := { id : U8, at : U64 }.{
	is_eq : Tagged, Tagged -> Bool
	is_eq = |a, b| a.id == b.id

	to_hash : Tagged, Hasher -> Hasher
	to_hash = |tagged, hasher| Hasher.write_u64(hasher, tagged.id.to_u64())
}

positions : List((Tagged, U64)) -> List(U64)
positions = |entries| entries.map(|(tagged, _)| tagged.at)

first_positions : List(U8) -> List(U64)
first_positions = |keys| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		k = keys.get($i) ?? crash "first_positions index"
		var $seen = False
		var $j = 0
		while $j < $i {
			if (keys.get($j) ?? crash "first_positions earlier") == k {
				$seen = True
			}
			$j = $j + 1
		}
		if !$seen {
			$out = $out.append($i)
		}
		$i = $i + 1
	}
	$out
}

representatives! : List(U8) => {}
representatives! = |keys| {
	items = keys.map_with_index(|id, at| Tagged.{ id, at })
	got = positions(items.tally().to_list())
	first = first_positions(keys)
	if got != first {
		crash "tally did not keep the first of the equal items"
	}
	if first.len() < keys.len() {
		last = got.map(
			|at| {
				id = keys.get(at) ?? crash "last index"
				var $last = at
				var $i = at
				while $i < keys.len() {
					if (keys.get($i) ?? crash "last scan") == id {
						$last = $i
					}
					$i = $i + 1
				}
				$last
			},
		)
		if last == first {
			crash "keeping the last representative went undetected"
		}
		Star.mark!("mutant:last representative")
	}
}

witnesses! : List(U8) => {}
witnesses! = |keys| {
	counts = model(keys)
	got = pairs(counts, ListHoProbe.u64)
	real = keys.map(|k| k.to_u64()).tally().to_list()
	if real != got {
		crash "tally disagrees with the model"
	}
	match got {
		[(item, n), .. as rest] => {
			if [(item, n + 1)].concat(rest) == real {
				crash "an off-by-one count went undetected"
			}
			Star.mark!("mutant:count off by one")
			if rest == real {
				crash "a missing entry went undetected"
			}
			Star.mark!("mutant:missing entry")
			if !rest.is_empty() {
				if rest.append((item, n)) == real {
					crash "reordered entries went undetected"
				}
				Star.mark!("mutant:reordered")
			}
		}
		[] => {}
	}
}

zst! : List(U8), ListHoProbe.Shape => {}
zst! = |keys, shape| {
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	counted = input.tally().to_list()
	expected = if (keys.is_empty()) [] else [({}, keys.len())]
	if counted != expected or keep != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST tally gave a wrong result"
	}
	if base > Star.live_alloc_count!() {
		crash "ZST tally over-released"
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.keys.len() > 40 {
		return Fuzz.reject
	}
	keys = narrow(input.keys, input.rule)
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		tally!(keys, shape, ListHoProbe.u64, 0, ListHoProbe.heap_none)
		tally!(keys, shape, text, "", ListHoProbe.heap_text)
		tally!(keys, shape, texts, [], ListHoProbe.heap_texts)
		ListHoProbe.settled!(base, || "tally of a ${ListHoProbe.name(shape)} list")
		zst!(keys, shape)
		ListHoProbe.settled!(base, || "ZST tally of a ${ListHoProbe.name(shape)} list")
	}
	representatives!(keys)
	witnesses!(keys)
	ListHoProbe.settled!(base, || "tally witnesses")
	distinct = model(keys).len()
	if keys.is_empty() {
		Star.mark!("empty")
	} else if distinct == 1 {
		Star.mark!("one distinct")
	} else if distinct == keys.len() {
		Star.mark!("all distinct")
	} else {
		Star.mark!("repeats")
	}
	if distinct > 16 {
		Star.mark!("grown")
	}
	Fuzz.keep
}

example : Str, List(U8), U8 -> Fuzz.Example(Input)
example = |name, keys, rule| Fuzz.example({ name, revision: "1", make: || { keys, rule } })

property = Fuzz.target_with!({
	name: "listHoTally",
	generator: { keys: ListHoProbe.small, rule: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], 0),
		example("singleton", [6], 0),
		example("one distinct", ListHoProbe.ramp(9, 3), 1),
		example("all distinct", ListHoProbe.ramp(40, 1), 0),
		example("repeats", ListHoProbe.ramp(40, 1), 5),
		example("inline and heap", [0, 1, 4, 5, 0, 1, 255, 4], 0),
	],
}).with_goals([
	"empty",
	"one distinct",
	"all distinct",
	"repeats",
	"grown",
	"mutant:last representative",
	"mutant:count off by one",
	"mutant:missing entry",
	"mutant:reordered",
])

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n).map_with_index(|x, i| x + i)

target = Star.suite([
	property,
	Bench.workload({ name: "tally distinct", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.tally(), max_growth: Linear }),
	Bench.workload({ name: "tally repeats", cases: ListHoProbe.sizes, setup: |n| numbers(n).map(|x| x % 16), run: |xs| xs.tally(), max_growth: Linear }),
])
