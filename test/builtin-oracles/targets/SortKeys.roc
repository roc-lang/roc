import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
import SortIndexed
import SortProbe

SortKeys :: {}.{
	Item : { key : U64, position : U64 }
	Input : { values : List(U64), modulus : U8 }

	compare : Item, Item -> [Before, Same, After]
	compare = |a, b| {
		if a.key < b.key {
			Before
		} else if a.key > b.key {
			After
		} else {
			Same
		}
	}

	# A zero modulus keeps the whole value as the key.
	reduce : U64, U8 -> U64
	reduce = |value, modulus| if (modulus == 0) value else value % modulus.to_u64()

	# Order by the low 32 bits of each key, as a comparison that drops the
	# high word would.
	low_word : Item -> Item
	low_word = |item| { ..item, key: item.key % 4294967296 }

	input : U64 -> Input
	input = |n| { values: SortProbe.sample(n), modulus: 7 }

	items : Input -> List(Item)
	items = |case| case.values.map_with_index(|v, i| { key: reduce(v, case.modulus), position: i })

	target : Str, Bool, SortProbe.Storage, (List(Item) -> List(Item)) -> Target
	target = |name, descending, storage, sort| {
		property = Fuzz.target_with!({
			name,
			examples: SortProbe.examples(input).concat([
				Fuzz.example({ name: "all-tied", revision: "1", make: || { values: [1, 3, 5], modulus: 2 } }),
				Fuzz.example({ name: "distinct", revision: "1", make: || { values: [0, U64.highest], modulus: 4 } }),
				# Keys that order differently by their low byte, low word or sign.
				Fuzz.example({ name: "wide keys", revision: "1", make: || { values: [U64.highest, 0, 9223372036854775808, 9223372036854775807, 4294967296, 4294967295, 256, 255, U64.highest, 1], modulus: 0 } }),
			]),
			generator: Fuzz.map2(Fuzz.list(Fuzz.u64, 400), Fuzz.u8_in(0, 64), |values, modulus| { values, modulus }),
			test!: |case| {
				n = case.values.len()
				if n > 400 {
					return Fuzz.reject
				}
				SortProbe.boundary!(n)
				data = items(case)
				{ value, stats } = Star.measure!("sort", || sort(data))
				SortProbe.check_budget!(n, storage, stats)
				model = {
					length: n,
					original: |i| {
						v = case.values.get(i) ?? crash "missing input"
						{ key: reduce(v, case.modulus), position: i }
					},
					position: |item| item.position,
					reindex: |item, position| { ..item, position },
					damage: |item| { ..item, key: item.key.plus_wrap(1) },
					order: |a, b| {
						if a.key == b.key {
							Same
						} else if (a.key > b.key) == descending {
							Before
						} else {
							After
						}
					},
				}
				SortIndexed.check!(model, value)
				# Swap the first adjacent pair that a low-word comparison
				# would order the other way.
				var $i = 1.U64
				while $i < n {
					a = value.get($i - 1) ?? crash "missing predecessor"
					b = value.get($i) ?? crash "missing successor"
					if (model.order)(low_word(a), low_word(b)) == After {
						if SortIndexed.inspect(model, value.swap($i - 1, $i) ?? crash "bad swap") != Inversion {
							crash "a low-word key order went undetected"
						}
						Star.mark!("mutant:low word key")
						break
					}
					$i = $i + 1
				}
				Fuzz.keep
			},
			show: Str.inspect,
		}).with_goals(SortProbe.boundaries.concat(SortIndexed.stable_goals).concat(["mutant:low word key"]))
		Star.suite([
			property,
			Bench.in_place({ name: "keyed", cases: SortProbe.sizes, setup: |n| items(input(n)), update: sort, max_growth: NLogN }),
		])
	}
}
