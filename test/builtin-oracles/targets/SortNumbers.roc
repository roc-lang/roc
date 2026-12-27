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

	# The same insertion, ordered only by the low 32 bits of each value, as a
	# comparison that drops the high word would order them.
	low_word_reference : List(U64), Bool -> List(U64)
	low_word_reference = |values, descending| {
		var $result = List.with_capacity(values.len())
		for value in values {
			low = value % 4294967296
			var $index = 0.U64
			for item in $result {
				if if (descending) item % 4294967296 < low else item % 4294967296 > low {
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
		# Values that order differently by their low words or as signed integers.
		words = Fuzz.example({ name: "word halves", revision: "1", make: || [18446744069414584320, 4294967296, 4294967295, 9223372036854775808, 9223372036854775807, 2147483648, 1, 0, 4294967296] })
		pairs = [[1, 0], [0, 1]].map_with_index(|pair, i| Fuzz.example({ name: "pair-${i.to_str()}", revision: "1", make: || pair }))
		property = Fuzz.target_with!({
			name,
			examples: SortProbe.examples(SortProbe.sample).append(edge).append(words).concat(pairs),
			generator: Fuzz.list(Fuzz.u64, 400),
			test!: |values| {
				n = values.len()
				if n > 400 {
					return Fuzz.reject
				}
				SortProbe.boundary!(n)
				expected = reference(values, descending)
				low_words = low_word_reference(values, descending)
				# Copy the input before the region so the sort still owns it uniquely.
				unsorted = values.map(|value| value)
				{ value, stats } = Star.measure!("sort", || sort(values))
				SortProbe.check_budget!(n, Direct(8), stats)
				check!(expected, value)
				if low_words != expected {
					if inspect(expected, low_words) != Content {
						crash "sort oracle accepted a low-word ordering"
					}
					Star.mark!("mutant:low word order")
				}
				if unsorted != expected {
					if inspect(expected, unsorted) != Content {
						crash "sort oracle accepted the unsorted input"
					}
					Star.mark!("mutant:unchanged input")
				}
				Fuzz.keep
			},
			show: Str.inspect,
		}).with_goals(goals.concat(["mutant:low word order", "mutant:unchanged input"]))
		Star.suite([
			property,
			Bench.in_place({ name: "numbers", cases: SortProbe.sizes, setup: SortProbe.sample, update: sort, max_growth: NLogN }),
		])
	}
}
