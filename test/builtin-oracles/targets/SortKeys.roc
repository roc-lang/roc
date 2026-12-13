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

	input : U64 -> Input
	input = |n| { values: SortProbe.sample(n), modulus: 7 }

	items : Input -> List(Item)
	items = |case| case.values.map_with_index(|v, i| { key: v % case.modulus.to_u64(), position: i })

	target : Str, Bool, SortProbe.Storage, (List(Item) -> List(Item)) -> Target
	target = |name, descending, storage, sort| {
		property = Fuzz.target_with!({
			name,
			examples: SortProbe.examples(input).concat([
				Fuzz.example({ name: "all-tied", revision: "1", make: || { values: [1, 3, 5], modulus: 2 } }),
				Fuzz.example({ name: "distinct", revision: "1", make: || { values: [0, U64.highest], modulus: 4 } }),
			]),
			generator: Fuzz.map2(Fuzz.list(Fuzz.u64, 400), Fuzz.u8_in(1, 64), |values, modulus| { values, modulus }),
			test!: |case| {
				n = case.values.len()
				if n > 400 or case.modulus == 0 {
					return Fuzz.reject
				}
				SortProbe.boundary!(n)
				data = items(case)
				{ value, stats } = Star.measure!("sort", || sort(data))
				SortProbe.check_budget!(n, storage, stats)
				SortIndexed.check!(
					{
						length: n,
						original: |i| {
							v = case.values.get(i) ?? crash "missing input"
							{ key: v % case.modulus.to_u64(), position: i }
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
					},
					value,
				)
				Fuzz.keep
			},
			show: Str.inspect,
		}).with_goals(SortProbe.boundaries.concat(SortIndexed.stable_goals))
		Star.suite([
			property,
			Bench.in_place({ name: "keyed", cases: SortProbe.sizes, setup: |n| items(input(n)), update: sort, max_growth: NLogN }),
		])
	}
}
