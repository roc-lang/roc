import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
import SortProbe

SortNumbers :: {}.{
	# Insertion into a separate buffer. The production sort never gets
	# access to this list, even for a sliced or aliased input.
	reference : List(U64), Bool -> List(U64)
	reference = |values, descending| {
		var $result = List.with_capacity(values.len())
		for value in values {
			var $index = 0.U64
			for item in $result {
				if if (descending) item < value else item > value {
					break
				}
				$index = $index + 1
			}
			$result = $result.insert($index, value) ?? crash "insertion past end"
		}
		$result
	}

	inspect : List(U64), List(U64) -> [Valid, Length, Content]
	inspect = |expected, actual| {
		if actual.len() != expected.len() {
			Length
		} else if actual != expected {
			Content
		} else {
			Valid
		}
	}

	goals : List(Str)
	goals = SortProbe.boundaries.concat(["mutant:lost item", "mutant:inversion", "mutant:duplicate"])

	check! : List(U64), List(U64) => {}
	check! = |expected, actual| {
		if inspect(expected, actual) != Valid {
			crash "expected ${Str.inspect(expected)}, sorted to ${Str.inspect(actual)}"
		}
		if actual.len() >= 2 {
			last = actual.len() - 1
			first = actual.get(0) ?? crash "no first item"
			if inspect(expected, actual.drop_last(1)) != Length {
				crash "sort oracle accepted a shorter list"
			}
			Star.mark!("mutant:lost item")
			if actual.get(last) != Ok(first) {
				if inspect(expected, actual.swap(0, last) ?? crash "bad swap") != Content {
					crash "sort oracle accepted reversed extremes"
				}
				Star.mark!("mutant:inversion")
				if inspect(expected, actual.set(last, first) ?? crash "bad index") != Content {
					crash "sort oracle accepted a duplicated extreme"
				}
				Star.mark!("mutant:duplicate")
			}
		}
	}

	target : Str, Bool, (List(U64) -> List(U64)) -> Target
	target = |name, descending, sort| {
		edge = Fuzz.example({ name: "extremes", revision: "1", make: || [U64.highest, 1, 0, U64.highest, 0] })
		property = Fuzz.target_with!({
			name,
			examples: SortProbe.examples(SortProbe.sample).append(edge),
			generator: Fuzz.list(Fuzz.u64, 400),
			test!: |values| {
				n = values.len()
				if n > 400 {
					return Fuzz.reject
				}
				SortProbe.boundary!(n)
				expected = reference(values, descending)
				{ value, stats } = Star.measure!("sort", || sort(values))
				SortProbe.check_budget!(n, Direct(8), stats)
				check!(expected, value)
				Fuzz.keep
			},
			show: Str.inspect,
		}).with_goals(goals)
		Star.suite([
			property,
			Bench.in_place({ name: "numbers", cases: SortProbe.sizes, setup: SortProbe.sample, update: sort, max_growth: NLogN }),
		])
	}
}
